package io.gitbub.nicolasfara.rstmanager.api

import java.util.UUID

import scala.concurrent.{ Future, Promise }
import scala.concurrent.ExecutionContext.Implicits.global
import scala.language.implicitConversions
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.*
import scala.scalajs.js.timers.setTimeout
import scala.util.{ Failure, Success }

import io.github.nicolasfara.rstmanager.api.Dtos.*
import io.github.nicolasfara.rstmanager.api.list.{ DeliveryNoteList, DeliveryNotePage, ListQuery, MaterialList, OrderList, Page }

import io.circe.{ Decoder, Encoder }
import io.circe.parser.decode
import io.circe.syntax.*
import io.gitbub.nicolasfara.rstmanager.auth.AuthService
import org.scalajs.dom

/**
 * Thin typed wrapper over the Fetch API for the RST Manager REST endpoints.
 *
 * Every call returns a `Future[Either[ApiError, A]]`: a `Left` carries the parsed [[Dtos.ApiError]] body (or a synthetic one for transport/decoding
 * failures), a `Right` the decoded payload.
 */
object ApiClient:
  type Result[A] = Either[ApiError, A]

  private val baseUrl = "/api/v1"

  // ---- Low-level ---------------------------------------------------------------------------------

  /**
   * Short-lived cache of the GET responses: concurrent identical GETs share one request, and a successful response is served again for a short while,
   * which avoids redundant fetches when several subscribers react to the same tick. Every mutation invalidates it when it starts and when it
   * completes (see [[ResponseCache]]), so a read issued after a mutation never gets the data from before it.
   */
  private val cacheTtlMs = 500.0
  private val cache = ResponseCache[(Int, String)](cacheTtlMs, () => js.Date.now(), (status, _) => isSuccess(status))

  /** Drops all cached responses; called on login/logout so no data leaks across sessions. */
  def clearCache(): Unit = cache.clear()

  /** A request body with its media type: JSON for most calls, the raw bytes of a file for uploads. */
  private final case class Payload(contentType: String, content: dom.BodyInit)

  private def jsonPayload(body: Option[String]): Option[Payload] = body.map(json => Payload("application/json", json))

  /** Media type of an Excel workbook (`.xlsx`). */
  private val xlsxMediaType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"

  /** The fetch options of a request: `method`, the bearer token (when there is one), and the `payload` with its `Content-Type`. */
  private def requestInit(method: dom.HttpMethod, token: Option[String], payload: Option[Payload]): dom.RequestInit =
    val init = new dom.RequestInit {}
    init.method = method
    val headers = new dom.Headers()
    token.foreach(value => headers.append("Authorization", s"Bearer $value"))
    payload.foreach { p =>
      headers.append("Content-Type", p.contentType)
      init.body = p.content
    }
    init.headers = headers
    init

  /** Token acquisition happens here, past the cache/dedup short-circuits, so `updateToken` runs only when a request actually goes out. */
  private def authedFetch(method: dom.HttpMethod, path: String, payload: Option[Payload]): Future[(Int, String)] =
    AuthService.bearerToken().flatMap { tokenOpt =>
      dom.fetch(baseUrl + path, requestInit(method, tokenOpt, payload)).flatMap(response => response.text().map(text => (response.status, text)))
    }

  /** Backoff for GETs hitting a backend that is (re)starting behind the proxy: ~15s in total, the spinner stays up meanwhile. */
  private val transientRetryDelaysMs = List(500, 1000, 2000, 4000, 8000)

  /** Gateway statuses the proxy emits when the backend is unreachable; the request never got a real answer, so a GET is safe to repeat. */
  private def isTransient(status: Int): Boolean = status == 502 || status == 503 || status == 504

  private def delay(ms: Int): Future[Unit] =
    val promise = Promise[Unit]()
    setTimeout(ms.toDouble)(promise.success(()))
    promise.future

  private def fetchWithRetry(path: String, delays: List[Int]): Future[(Int, String)] =
    val attempt = authedFetch(dom.HttpMethod.GET, path, None)
    delays match
      case Nil => attempt
      case next :: rest =>
        attempt.transformWith {
          case Success((status, _)) if isTransient(status) => delay(next).flatMap(_ => fetchWithRetry(path, rest))
          case Failure(_) => delay(next).flatMap(_ => fetchWithRetry(path, rest))
          case done => Future.fromTry(done)
        }

  /** How long a downloaded file's blob URL stays alive: revoking it right after the click can cancel the download in some browsers. */
  private val blobUrlLifetimeMs = 10000.0

  /**
   * Downloads the file at `path` (authenticated `GET`, never cached) and lets the browser save it as `fileName`: the response body becomes a blob
   * URL, opened through a temporary `<a download>`. A non-2xx response is parsed as an [[Dtos.ApiError]], and a 401 drops the session, as for every
   * call.
   */
  def download(path: String, fileName: String): Future[Result[Unit]] =
    AuthService
      .bearerToken()
      .flatMap(tokenOpt => dom.fetch(baseUrl + path, requestInit(dom.HttpMethod.GET, tokenOpt, None)))
      .flatMap { response =>
        val result: Future[Result[Unit]] =
          if isSuccess(response.status) then response.blob().map(saveBlob(_, fileName))
          else
            response.text().map { text =>
              handleUnauthorized(response.status)
              Left(parseError(response.status, text))
            }
        result
      }
      .recover(networkError)

  /** Hands `blob` to the browser as a download named `fileName`. */
  private def saveBlob(blob: dom.Blob, fileName: String): Result[Unit] =
    dom.document.createElement("a") match
      case anchor: dom.HTMLAnchorElement =>
        val url = dom.URL.createObjectURL(blob)
        anchor.href = url
        anchor.download = fileName
        anchor.style.display = "none"
        dom.document.body.appendChild(anchor)
        anchor.click()
        dom.document.body.removeChild(anchor)
        js.timers.setTimeout(blobUrlLifetimeMs)(dom.URL.revokeObjectURL(url))
        Right(())
      case _ => Left(ApiError("download-error", "Il browser non consente di scaricare il file.", Nil))

  private def rawSend(method: dom.HttpMethod, path: String, body: Option[String]): Future[(Int, String)] =
    // String comparison sidesteps the missing CanEqual instance on dom.HttpMethod under -language:strictEquality.
    if method.toString == "GET" then cache.get(path)(() => fetchWithRetry(path, transientRetryDelaysMs))
    else mutation(authedFetch(method, path, jsonPayload(body)))

  /**
   * Runs a request that changes server data: the cached reads are invalidated when it starts and again when it completes, so neither a cached
   * response nor a read still in flight from before it is served afterwards.
   */
  private def mutation[A](request: => Future[A]): Future[A] =
    cache.invalidate()
    val response = request
    response.onComplete(_ => cache.invalidate())
    response

  private def parseError(status: Int, text: String): ApiError =
    decode[ApiError](text).getOrElse(ApiError("http-error", s"HTTP $status", if text.isEmpty then Nil else List(text)))

  private def isSuccess(status: Int): Boolean = status >= 200 && status < 300

  private def errorMessage(err: Throwable): String = Option[String](err.getMessage).getOrElse("Errore di rete")

  /** A transport failure (no response at all) as an [[Dtos.ApiError]]. */
  private def networkError[A]: PartialFunction[Throwable, Result[A]] = { case err => Left(ApiError("network-error", errorMessage(err), Nil)) }

  /** A 401 means the token no longer satisfies the server: drop the session and go through the hosted login again. */
  private def handleUnauthorized(status: Int): Unit =
    if status == 401 then AuthService.forceReauth()

  /** A 2xx response decoded as `A`; any other status parsed as an [[Dtos.ApiError]] (a 401 also drops the session). */
  private def decodeResponse[A: Decoder](status: Int, text: String): Result[A] =
    if isSuccess(status) then decode[A](text).left.map(err => ApiError("decode-error", s"Cannot decode response: ${err.getMessage}", List(text)))
    else
      handleUnauthorized(status)
      Left(parseError(status, text))

  private def sendJson[A: Decoder](method: dom.HttpMethod, path: String, body: Option[String]): Future[Result[A]] =
    rawSend(method, path, body).map((status, text) => decodeResponse[A](status, text)).recover(networkError)

  private def sendUnit(method: dom.HttpMethod, path: String, body: Option[String]): Future[Result[Unit]] =
    rawSend(method, path, body).map { (status, text) =>
      if isSuccess(status) then Right(())
      else
        handleUnauthorized(status)
        Left(parseError(status, text))
    }.recover(networkError)

  private def jsonBody[A: Encoder](value: A): Option[String] = Some(value.asJson.noSpaces)

  /** `GET path`, decoded as `A`. */
  private def get[A: Decoder](path: String): Future[Result[A]] = sendJson(dom.HttpMethod.GET, path, None)

  /** `POST path` with the JSON `body` (if any), decoded as `A`. */
  private def post[A: Decoder](path: String, body: Option[String]): Future[Result[A]] = sendJson(dom.HttpMethod.POST, path, body)

  /** `PUT path` with the JSON `body`, decoded as `A`. */
  private def put[A: Decoder](path: String, body: Option[String]): Future[Result[A]] = sendJson(dom.HttpMethod.PUT, path, body)

  /** `DELETE path`, answering the updated resource decoded as `A`. */
  private def delete[A: Decoder](path: String): Future[Result[A]] = sendJson(dom.HttpMethod.DELETE, path, None)

  /** `DELETE path`, answering no content. */
  private def deleteUnit(path: String): Future[Result[Unit]] = sendUnit(dom.HttpMethod.DELETE, path, None)

  /**
   * `POST path` with the bytes of an Excel workbook `file` as the body, decoded as `A`. A real upload (not `dryRun`) changes the data, so it
   * invalidates the cached reads like any mutation.
   */
  private def upload[A: Decoder](path: String, file: dom.File, dryRun: Boolean): Future[Result[A]] =
    val bytes: dom.Blob = file
    val send = () => authedFetch(dom.HttpMethod.POST, path, Some(Payload(xlsxMediaType, bytes)))
    val response = if dryRun then send() else mutation(send())
    response.map((status, text) => decodeResponse[A](status, text)).recover(networkError)

  /** Every row of a paged collection (see [[PagedReads.all]]); a second reading must not be answered by the cached pages of the first. */
  private def every[A](page: ListQuery => Future[Result[Page[A]]])(id: A => UUID): Future[Result[List[A]]] =
    PagedReads.all(page, () => cache.invalidate())(id)

  // ---- Employees ---------------------------------------------------------------------------------

  def pageOfEmployees(query: ListQuery): Future[Result[Page[EmployeeResponse]]] = get(s"/employees${queryString(query.toParams)}")
  def allEmployees(): Future[Result[List[EmployeeResponse]]] = every(pageOfEmployees)(_.id)
  def getEmployee(id: UUID): Future[Result[EmployeeResponse]] = get(s"/employees/$id")
  def createEmployee(request: EmployeeRequest): Future[Result[EmployeeResponse]] =
    post("/employees", jsonBody(request))
  def updateEmployee(id: UUID, request: EmployeeRequest): Future[Result[EmployeeResponse]] =
    put(s"/employees/$id", jsonBody(request))
  def deleteEmployee(id: UUID): Future[Result[Unit]] = deleteUnit(s"/employees/$id")

  // ---- Company calendar --------------------------------------------------------------------------

  def listClosures(): Future[Result[List[ClosureResponse]]] = get("/company-calendar/closures")
  def createClosure(request: ClosureRequest): Future[Result[ClosureResponse]] =
    post("/company-calendar/closures", jsonBody(request))
  def updateClosure(id: UUID, request: ClosureRequest): Future[Result[ClosureResponse]] =
    put(s"/company-calendar/closures/$id", jsonBody(request))
  def deleteClosure(id: UUID): Future[Result[Unit]] = deleteUnit(s"/company-calendar/closures/$id")

  // ---- Customers ---------------------------------------------------------------------------------

  def pageOfCustomers(query: ListQuery): Future[Result[Page[CustomerResponse]]] = get(s"/customers${queryString(query.toParams)}")
  def allCustomers(): Future[Result[List[CustomerResponse]]] = every(pageOfCustomers)(_.id)
  def getCustomer(id: UUID): Future[Result[CustomerResponse]] = get(s"/customers/$id")
  def createCustomer(request: CustomerRequest): Future[Result[CustomerResponse]] =
    post("/customers", jsonBody(request))
  def updateCustomer(id: UUID, request: CustomerRequest): Future[Result[CustomerResponse]] =
    put(s"/customers/$id", jsonBody(request))
  def deleteCustomer(id: UUID): Future[Result[Unit]] = deleteUnit(s"/customers/$id")

  // ---- Tasks (catalog) ---------------------------------------------------------------------------

  def pageOfTasks(query: ListQuery): Future[Result[Page[TaskResponse]]] = get(s"/tasks${queryString(query.toParams)}")
  def allTasks(): Future[Result[List[TaskResponse]]] = every(pageOfTasks)(_.id)
  def getTask(id: UUID): Future[Result[TaskResponse]] = get(s"/tasks/$id")
  def createTask(request: TaskRequest): Future[Result[TaskResponse]] =
    post("/tasks", jsonBody(request))
  def updateTask(id: UUID, request: TaskRequest): Future[Result[TaskResponse]] =
    put(s"/tasks/$id", jsonBody(request))
  def deleteTask(id: UUID): Future[Result[Unit]] = deleteUnit(s"/tasks/$id")

  // ---- Manufacturings (catalog) ------------------------------------------------------------------

  def pageOfManufacturingCatalog(query: ListQuery): Future[Result[Page[ManufacturingCatalogResponse]]] = get(
    s"/manufacturings${queryString(query.toParams)}",
  )
  def allManufacturingCatalog(): Future[Result[List[ManufacturingCatalogResponse]]] = every(pageOfManufacturingCatalog)(_.id)
  def readManufacturingCatalog(id: UUID): Future[Result[ManufacturingCatalogResponse]] = get(s"/manufacturings/$id")
  def createManufacturingCatalog(request: ManufacturingCatalogRequest): Future[Result[ManufacturingCatalogResponse]] =
    post("/manufacturings", jsonBody(request))
  def updateManufacturingCatalog(id: UUID, request: ManufacturingCatalogRequest): Future[Result[ManufacturingCatalogResponse]] =
    put(s"/manufacturings/$id", jsonBody(request))
  def deleteManufacturingCatalog(id: UUID): Future[Result[Unit]] = deleteUnit(s"/manufacturings/$id")

  // ---- Orders ------------------------------------------------------------------------------------

  /** The page of the orders `query` asks for, with one of `statuses` (any when empty). */
  def pageOfOrders(query: ListQuery, statuses: List[String]): Future[Result[Page[OrderResponse]]] =
    get(s"/orders${queryString(query.toParams ++ statuses.map(status => OrderList.statusParam -> Some(status)))}")

  /** The orders in progress or suspended. */
  def allOpenOrders(): Future[Result[List[OrderResponse]]] = every(pageOfOrders(_, OrderList.openStatuses))(_.id)
  def nextOrderNumber(): Future[Result[NextOrderNumberResponse]] = get("/orders/next-number")
  def getOrder(id: UUID): Future[Result[OrderResponse]] = get(s"/orders/$id")
  def createOrder(request: OrderRequest): Future[Result[OrderResponse]] =
    post("/orders", jsonBody(request))
  def updateOrder(id: UUID, request: OrderUpdateRequest): Future[Result[OrderResponse]] =
    put(s"/orders/$id", jsonBody(request))
  def orderTransition(id: UUID, request: TransitionRequest): Future[Result[OrderResponse]] =
    post(s"/orders/$id/transitions", jsonBody(request))
  def updateScheduledTask(
      orderId: UUID,
      manufacturingId: UUID,
      taskId: UUID,
      request: TaskProgressUpdateRequest,
  ): Future[Result[OrderResponse]] =
    put(s"/orders/$orderId/manufacturings/$manufacturingId/tasks/$taskId", jsonBody(request))

  /**
   * Completes a whole manufacturing (Operator): its open tasks are closed and the manufacturing is completed; when it was the last open one, the
   * order is completed too.
   */
  def completeManufacturing(orderId: UUID, manufacturingId: UUID): Future[Result[OrderResponse]] =
    post(s"/orders/$orderId/manufacturings/$manufacturingId/complete", None)

  /**
   * Completes one scheduled task (Operator) together with every task it transitively depends on that is still open, atomically; the manufacturing and
   * then the order are completed too when nothing is left open.
   */
  def completeTaskWithDependencies(orderId: UUID, manufacturingId: UUID, taskId: UUID): Future[Result[OrderResponse]] =
    post(s"/orders/$orderId/manufacturings/$manufacturingId/tasks/$taskId/complete", None)
  def addManufacturing(orderId: UUID, request: ManufacturingDto): Future[Result[OrderResponse]] =
    post(s"/orders/$orderId/manufacturings", jsonBody(request))
  def removeManufacturing(orderId: UUID, manufacturingId: UUID): Future[Result[OrderResponse]] =
    delete(s"/orders/$orderId/manufacturings/$manufacturingId")
  def updateManufacturing(orderId: UUID, manufacturingId: UUID, request: ManufacturingUpdateRequest): Future[Result[OrderResponse]] =
    put(s"/orders/$orderId/manufacturings/$manufacturingId", jsonBody(request))
  def updateOrderDependencies(orderId: UUID, request: OrderDependenciesUpdateRequest): Future[Result[OrderResponse]] =
    put(s"/orders/$orderId/dependencies", jsonBody(request))
  def updateTaskDependencies(orderId: UUID, manufacturingId: UUID, request: TaskDependenciesUpdateRequest): Future[Result[OrderResponse]] =
    put(s"/orders/$orderId/manufacturings/$manufacturingId/dependencies", jsonBody(request))
  def addManufacturingTask(orderId: UUID, manufacturingId: UUID, request: AddTaskRequest): Future[Result[OrderResponse]] =
    post(s"/orders/$orderId/manufacturings/$manufacturingId/tasks", jsonBody(request))
  def removeManufacturingTask(orderId: UUID, manufacturingId: UUID, taskId: UUID): Future[Result[OrderResponse]] =
    delete(s"/orders/$orderId/manufacturings/$manufacturingId/tasks/$taskId")
  def setPreferredEmployee(orderId: UUID, manufacturingId: UUID, employeeId: Option[UUID]): Future[Result[OrderResponse]] =
    put(s"/orders/$orderId/manufacturings/$manufacturingId/employee", jsonBody(SetPreferredEmployeeRequest(employeeId)))
  def setTaskPreferredEmployee(orderId: UUID, manufacturingId: UUID, taskId: UUID, employeeId: Option[UUID]): Future[Result[OrderResponse]] =
    put(s"/orders/$orderId/manufacturings/$manufacturingId/tasks/$taskId/employee", jsonBody(SetPreferredEmployeeRequest(employeeId)))

  /**
   * Replaces the material lines of a manufacturing (Operator; only while the order is in progress or suspended, 409 `order-not-editable` otherwise).
   * A line without `unitPrice` keeps its frozen price, or a new line freezes the material's current customer price.
   */
  def setManufacturingMaterials(orderId: UUID, manufacturingId: UUID, materials: List[MaterialLineDto]): Future[Result[OrderResponse]] =
    put(s"/orders/$orderId/manufacturings/$manufacturingId/materials", jsonBody(MaterialsUpdateRequest(materials)))
  def deleteOrder(id: UUID, reason: Option[String]): Future[Result[Unit]] =
    deleteUnit(s"/orders/$id${queryString(List("reason" -> reason))}")

  // ---- Planning ----------------------------------------------------------------------------------

  def currentPlanning(): Future[Result[PlanningStateDto]] = get("/planning/attempts/current")
  def createPlanningAttempt(request: PlanningAttemptRequest): Future[Result[PlanningAttemptResponse]] =
    post("/planning/attempts", jsonBody(request))
  def simulateOrder(request: OrderSimulationRequest): Future[Result[OrderSimulationResponse]] =
    post("/planning/simulate", jsonBody(request))
  def checkOrder(request: OrderRequest): Future[Result[OrderFeasibilityResponse]] =
    post("/planning/orders/check", jsonBody(request))

  // ---- Warehouse ---------------------------------------------------------------------------------

  /** Every active supplier, for the selectors; the registry reads [[pageOfSuppliers]]. */
  def allSuppliers(): Future[Result[List[SupplierResponse]]] = every(pageOfSuppliers)(_.id)
  def pageOfSuppliers(query: ListQuery): Future[Result[Page[SupplierResponse]]] = get(s"/warehouse/suppliers${queryString(query.toParams)}")
  def getSupplier(id: UUID): Future[Result[SupplierResponse]] = get(s"/warehouse/suppliers/$id")
  def createSupplier(request: SupplierRequest): Future[Result[SupplierResponse]] =
    post("/warehouse/suppliers", jsonBody(request))
  def updateSupplier(id: UUID, request: SupplierRequest): Future[Result[SupplierResponse]] =
    put(s"/warehouse/suppliers/$id", jsonBody(request))
  def deleteSupplier(id: UUID): Future[Result[Unit]] = deleteUnit(s"/warehouse/suppliers/$id")

  /** Every material, for the selectors; the registry reads [[pageOfMaterials]]. */
  def allMaterials(includeArchived: Boolean): Future[Result[List[MaterialResponse]]] = every(pageOfMaterials(_, includeArchived))(_.id)
  def pageOfMaterials(query: ListQuery, includeArchived: Boolean): Future[Result[Page[MaterialResponse]]] =
    val archived = MaterialList.includeArchivedParam -> Option.when(includeArchived)("true")
    get(s"/warehouse/materials${queryString(query.toParams :+ archived)}")

  /** A material, active or archived. */
  def getMaterial(id: UUID): Future[Result[MaterialResponse]] = get(s"/warehouse/materials/$id")
  def createMaterial(request: MaterialRequest): Future[Result[MaterialResponse]] =
    post("/warehouse/materials", jsonBody(request))
  def updateMaterial(id: UUID, request: MaterialRequest): Future[Result[MaterialResponse]] =
    put(s"/warehouse/materials/$id", jsonBody(request))

  /**
   * Bulk import of materials from an Excel workbook (Admin): the `.xlsx` bytes are the request body, not a multipart form. With `dryRun` the server
   * only validates the file and says what an upload would do; otherwise it saves everything or, on any problem, nothing (422 `import-rejected` with
   * one detail per problem). A real import (it may also create suppliers) invalidates the cached reads when it starts and again when the response
   * arrives, since the import can take a while and reads made meanwhile may be stale.
   */
  def importMaterials(file: dom.File, dryRun: Boolean): Future[Result[MaterialImportResponse]] =
    upload(s"/warehouse/materials/import${queryString(List("dryRun" -> Some(dryRun.toString)))}", file, dryRun)

  /**
   * Downloads the update workbook (Viewer): every active material with its MPNs and today's stock, in the columns read back by
   * [[bulkUpdateMaterials]], saved as `aggiornamento-magazzino-<today>.xlsx`.
   */
  def downloadUpdateTemplate(today: String): Future[Result[Unit]] =
    download("/warehouse/materials/update-template.xlsx", s"aggiornamento-magazzino-${today.trim}.xlsx")

  /**
   * Bulk update of existing materials from the edited update workbook (Admin), sent as in [[importMaterials]]: with `dryRun` the server only says
   * what an upload would change; otherwise it updates the materials and records the stock adjustments. A file refused as a whole is a 422
   * `import-rejected` with one detail per problem. A real upload invalidates the cached reads like the import.
   */
  def bulkUpdateMaterials(file: dom.File, dryRun: Boolean): Future[Result[MaterialBulkUpdateResponse]] =
    upload(s"/warehouse/materials/bulk-update${queryString(List("dryRun" -> Some(dryRun.toString)))}", file, dryRun)

  /** `DELETE` on a material archives it: it stays readable (with `includeArchived`) for the warehouse history. */
  def archiveMaterial(id: UUID): Future[Result[Unit]] = deleteUnit(s"/warehouse/materials/$id")

  def recordPurchase(materialId: UUID, request: PurchaseRequest): Future[Result[MovementRecordedResponse]] =
    post(s"/warehouse/materials/$materialId/purchases", jsonBody(request))
  def recordUnload(materialId: UUID, request: UnloadRequest): Future[Result[MovementRecordedResponse]] =
    post(s"/warehouse/materials/$materialId/unloads", jsonBody(request))
  def recordAdjustment(materialId: UUID, request: AdjustmentRequest): Future[Result[MovementRecordedResponse]] =
    post(s"/warehouse/materials/$materialId/adjustments", jsonBody(request))

  /** Voids a movement (Admin); the server requires a non-blank `reason`. */
  def voidMovement(materialId: UUID, movementId: UUID, reason: String): Future[Result[Unit]] =
    deleteUnit(s"/warehouse/materials/$materialId/movements/$movementId${queryString(List("reason" -> Some(reason)))}")

  /** The movements of a material from `from` to `to` (`YYYY-MM-DD`, inclusive, both optional) with the running balance. */
  def listMovements(materialId: UUID, from: Option[String], to: Option[String]): Future[Result[MovementsResponse]] =
    get(s"/warehouse/materials/$materialId/movements${queryString(List("from" -> from, "to" -> to))}")

  /**
   * The page `query` asks for of the delivery notes ("DDT") dated from `from` to `to` (`YYYY-MM-DD`, inclusive) of `supplierId`, every filter
   * optional.
   */
  def pageOfDeliveryNotes(
      query: ListQuery,
      from: Option[String],
      to: Option[String],
      supplierId: Option[UUID],
  ): Future[Result[DeliveryNotePage]] =
    val filters =
      List(
        DeliveryNoteList.fromParam -> from,
        DeliveryNoteList.toParam -> to,
        DeliveryNoteList.supplierParam -> supplierId.map(_.toString),
      )
    get(s"/warehouse/delivery-notes${queryString(query.toParams ++ filters)}")
  def getDeliveryNote(id: UUID): Future[Result[DeliveryNoteResponse]] = get(s"/warehouse/delivery-notes/$id")

  /** Registers a delivery note (Operator): it loads the stock of every material of its lines. */
  def createDeliveryNote(request: DeliveryNoteRequest): Future[Result[DeliveryNoteResponse]] =
    post("/warehouse/delivery-notes", jsonBody(request))

  /** Replaces a delivery note (Operator): the server voids the stock loads of its previous version and records the new ones. */
  def updateDeliveryNote(id: UUID, request: DeliveryNoteRequest): Future[Result[DeliveryNoteResponse]] =
    put(s"/warehouse/delivery-notes/$id", jsonBody(request))

  /** Cancels a delivery note (Admin), removing the stock it loaded; the server requires a non-blank `reason`. */
  def cancelDeliveryNote(id: UUID, reason: String): Future[Result[DeliveryNoteResponse]] =
    post(s"/warehouse/delivery-notes/$id/cancel", jsonBody(CancelDeliveryNoteRequest(reason)))

  /** The warehouse at the end of day `at` (`YYYY-MM-DD`, not after today). */
  def warehouseState(at: String): Future[Result[WarehouseStateResponse]] =
    get(s"/warehouse/state${queryString(List("at" -> Some(at)))}")

  /** Downloads the Excel workbook of the warehouse at the end of day `at` (`YYYY-MM-DD`) as `magazzino-<at>.xlsx`. */
  def exportWarehouse(at: String): Future[Result[Unit]] =
    download(s"/warehouse/export.xlsx${queryString(List("at" -> Some(at)))}", s"magazzino-${at.trim}.xlsx")

  /** Incoming/outgoing stock value per `granularity` (`week` or `month`) bucket from `from` to `to`. */
  def warehouseFlows(from: String, to: String, granularity: String): Future[Result[FlowReportResponse]] =
    val query = queryString(List("from" -> Some(from), "to" -> Some(to), "granularity" -> Some(granularity)))
    get(s"/warehouse/flows$query")

  /** What was bought from each supplier, per MPN, from `from` to `to`. */
  def supplierSpend(from: String, to: String): Future[Result[SupplierSpendReportResponse]] =
    get(s"/warehouse/supplier-spend${queryString(List("from" -> Some(from), "to" -> Some(to)))}")

  /**
   * Stock, commitment of the open orders and availability per material, plus the manufacturings short of material. `excludeOrder` leaves an order out
   * of the demand (the form editing it counts its own lines).
   */
  def materialRequirements(excludeOrder: Option[UUID]): Future[Result[MaterialRequirementsResponse]] =
    get(s"/warehouse/material-requirements${queryString(List("excludeOrder" -> excludeOrder.map(_.toString)))}")

  /** `?a=1&b=2` from the present, non-blank parameters (values URI-encoded); empty when none is left. */
  private def queryString(params: List[(String, Option[String])]): String =
    val present = params.collect { case (name, Some(value)) if value.trim.nn.nonEmpty => s"$name=${js.URIUtils.encodeURIComponent(value.trim.nn)}" }
    if present.isEmpty then "" else present.mkString("?", "&", "")
end ApiClient
