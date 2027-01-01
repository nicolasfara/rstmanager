package io.github.nicolasfara.rstmanager.work.service

import java.time.ZonedDateTime
import java.util.{ Locale, UUID }

import io.github.nicolasfara.rstmanager.customer.domain.CustomerId
import io.github.nicolasfara.rstmanager.service.http.RequestParsing.{ formatDateTime as formatDate, parseDateTime as parseDate }
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.warehouse.service.MaterialApp.StoredMaterial
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.*
import io.github.nicolasfara.rstmanager.work.domain.order.*
import io.github.nicolasfara.rstmanager.work.domain.order.OrderDependencies.*
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.*

import cats.data.{ NonEmptyList, ValidatedNec }
import cats.syntax.all.*
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import io.github.iltotore.iron.*
import sttp.tapir.Schema

/**
 * JSON DTOs and conversions for the order REST API (request graph adapted from the planning input DTOs): the order creation request and the order
 * response here, the rest in [[OrderMaterialDtos]], [[OrderManufacturingDtos]] and [[OrderCommandDtos]], re-exported so that `OrderDtos.*` keeps
 * naming every DTO and codec.
 */
object OrderDtos:
  export OrderMaterialDtos.{ *, given }
  export OrderManufacturingDtos.{ *, given }
  export OrderCommandDtos.{ priorityToDomain as _, *, given }

  /** Dependency edges between the manufacturings of an order creation request, referenced by their position in `manufacturings`. */
  final case class ManufacturingDependencyByIndexDto(manufacturingIndex: Int, dependsOnIndexes: List[Int])

  object ManufacturingDependencyByIndexDto:
    val example: ManufacturingDependencyByIndexDto = ManufacturingDependencyByIndexDto(1, List(0))

  /** A new order; its number is not part of the request: the server assigns it ([[OrderNumbers]]). */
  final case class OrderRequest(
      customerId: UUID,
      creationDate: String,
      deliveryDate: String,
      promisedDeliveryDate: String,
      priority: String,
      manufacturings: List[ManufacturingDto],
      description: Option[String] = None,
      dependencies: Option[List[ManufacturingDependencyByIndexDto]] = None,
  ):
    /** The warehouse materials named by the material lines of every manufacturing. */
    def materialIds: List[MaterialId] = manufacturings.flatMap(_.materialIds).distinct

    /** The order `id` numbered `number`; each manufacturing gets the id `nextManufacturingId` draws (the caller suspends it in `IO`). */
    def toDomain(
        id: UUID,
        number: String :| OrderNumber,
        nextManufacturingId: () => UUID,
        catalog: MaterialCatalog,
    ): ValidatedNec[String, (OrderData, ZonedDateTime)] =
      val manufacturingIds = manufacturings.map(_ => nextManufacturingId())
      val manufacturingList = manufacturings
        .zip(manufacturingIds)
        .zipWithIndex
        .traverse { case ((manufacturing, manufacturingId), index) =>
          manufacturing.toDomain(s"manufacturings[$index]", manufacturingId, catalog)
        }
        .andThen(list => NonEmptyList.fromList(list).toValidNec("manufacturings: l'ordine deve avere almeno una lavorazione"))

      (
        parseDate(creationDate, "creationDate"),
        parseDate(deliveryDate, "deliveryDate"),
        parseDate(promisedDeliveryDate, "promisedDeliveryDate"),
        OrderCommandDtos.priorityToDomain(priority, "priority"),
        manufacturingList,
        dependencyGraph(manufacturingIds),
      ).mapN { (createdAt, expectedDelivery, promisedDelivery, orderPriority, manufacturingNel, manufacturingDependencies) =>
        (
          OrderData(
            OrderId(id),
            number,
            CustomerId(customerId),
            createdAt,
            expectedDelivery,
            orderPriority,
            manufacturingNel,
            description.map(_.trim.nn).filter(_.nonEmpty),
            manufacturingDependencies,
          ),
          promisedDelivery,
        )
      }
    end toDomain

    /** Resolves the index-based dependency entries against the generated manufacturing ids and validates the resulting graph. */
    private def dependencyGraph(manufacturingIds: List[UUID]): ValidatedNec[String, OrderDependencies] =
      val count = manufacturingIds.size
      def validIndex(value: Int, path: String): ValidatedNec[String, Int] =
        if value >= 0 && value < count then value.validNec
        else s"$path: deve indicare una lavorazione dell'ordine (indice fra 0 e ${count - 1}).".invalidNec

      dependencies
        .getOrElse(Nil)
        .zipWithIndex
        .traverse { case (dependency, index) =>
          val path = s"dependencies[$index]"
          (
            validIndex(dependency.manufacturingIndex, s"$path.manufacturingIndex"),
            dependency.dependsOnIndexes.zipWithIndex.traverse { case (dependsOnIndex, position) =>
              validIndex(dependsOnIndex, s"$path.dependsOnIndexes[$position]")
            },
          ).mapN { (sourceIndex, dependsOnIndexes) =>
            (manufacturingIds(sourceIndex), dependsOnIndexes.map(manufacturingIds(_)))
          }
        }
        .andThen { resolvedEdges =>
          val graph = resolvedEdges.foldLeft(OrderDependencies.empty) { case (current, (source, dependsOn)) =>
            current.addManufacturingDependencies(ScheduledManufacturingId(source), dependsOn.map(ScheduledManufacturingId(_)).toSet)
          }
          if graph.hasCycle then "dependencies: le dipendenze non devono formare un ciclo.".invalidNec
          else graph.validNec
        }
    end dependencyGraph
  end OrderRequest

  object OrderRequest:
    val example: OrderRequest =
      OrderRequest(
        UUID.fromString("00000000-0000-0000-0000-000000000201").nn,
        "2026-06-14T09:00:00.000Z",
        "2026-06-22T17:00:00.000Z",
        "2026-06-22T17:00:00.000Z",
        "urgent",
        List(ManufacturingDto.example),
      )

  final case class OrderResponse(
      id: UUID,
      number: String,
      customerId: UUID,
      status: String,
      priority: String,
      creationDate: String,
      deliveryDate: String,
      promisedDeliveryDate: Option[String],
      manufacturings: List[ManufacturingResponse],
      description: Option[String],
      dependencies: List[ManufacturingDependencyDto],
      materialsCost: String,
  )

  object OrderResponse:
    /** The warehouse materials named by the material lines of `order`, whose master data the response shows. */
    def materialIds(order: Order): List[MaterialId] =
      order.orderData.toList.flatMap(_.setOfManufacturing.toList.flatMap(_.info.materials.map(_.materialId))).distinct

    def fromDomain(order: Order, materials: Map[MaterialId, StoredMaterial]): Option[OrderResponse] =
      dataAndStatus(order).map { case (data, status, promised) =>
        OrderResponse(
          data.id.value,
          data.number,
          data.customerId.value,
          status,
          data.priority.toString.toLowerCase(Locale.ROOT).nn,
          formatDate(data.creationDate),
          formatDate(data.deliveryDate),
          promised.map(formatDate),
          data.setOfManufacturing.toList.map(ManufacturingDto.fromDomain(_, materials)),
          data.description,
          data.dependencies.toEdgePairs
            .groupMap(_._1)(_._2)
            .toList
            .map((manufacturingId, dependsOn) => ManufacturingDependencyDto(manufacturingId.value, dependsOn.map(_.value))),
          data.materialsCost.toDecimalString,
        )
      }

    private def dataAndStatus(order: Order): Option[(OrderData, String, Option[ZonedDateTime])] = order match
      case Order.NewOrder => None
      case Order.InProgressOrder(data, promised) => Some((data, "in_progress", Some(promised)))
      case Order.SuspendedOrder(data, promised, _, _) => Some((data, "suspended", Some(promised)))
      case Order.CompletedOrder(data, _, _) => Some((data, "completed", None))
      case Order.DeliveredOrder(data, _, _) => Some((data, "delivered", None))
      case Order.CancelledOrder(data, _, _) => Some((data, "cancelled", None))
  end OrderResponse

  /** The number the next created order would get. */
  final case class NextOrderNumberResponse(number: String)

  given Codec[ManufacturingDependencyByIndexDto] = deriveCodec
  given Codec[OrderRequest] = deriveCodec
  given Codec[OrderResponse] = deriveCodec
  given Codec[NextOrderNumberResponse] = deriveCodec

  given Schema[ManufacturingDependencyByIndexDto] = Schema.derived
  given Schema[OrderRequest] = Schema.derived
  given Schema[OrderResponse] = Schema.derived
  given Schema[NextOrderNumberResponse] = Schema.derived
end OrderDtos
