package io.github.nicolasfara.rstmanager.work.service

import java.util.UUID

import io.github.nicolasfara.rstmanager.service.http.ApiError
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingError
import io.github.nicolasfara.rstmanager.work.domain.task.TaskError

import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*
import sttp.model.StatusCode

class WorkHttpFailuresTest extends AnyFlatSpecLike:
  private val id: UUID = UUID.fromString("00000000-0000-0000-0000-000000000033").nn

  "TaskHttpApi.failure" should "answer every rejection with its status and code" in:
    val answers = List(TaskError.TaskAlreadyExists, TaskError.TaskNotFound, TaskError.TaskIdMismatch)
      .map(error => TaskHttpApi.failure(error, id))
      .map((status, body) => (status, body.code))

    answers shouldEqual List(
      (StatusCode.Conflict, "task-already-exists"),
      (StatusCode.NotFound, "not-found"),
      (StatusCode.Conflict, "task-id-mismatch"),
    )
    TaskHttpApi.failure(TaskError.TaskNotFound, id)._2 shouldEqual ApiError("not-found", "La task richiesta non esiste.", List(id.toString))

  "ManufacturingHttpApi.failure" should "answer every rejection with its status and code" in:
    val answers = List(
      ManufacturingError.ManufacturingAlreadyExists,
      ManufacturingError.ManufacturingNotFound,
      ManufacturingError.ManufacturingIdMismatch,
    ).map(error => ManufacturingHttpApi.failure(error, id)).map((status, body) => (status, body.code))

    answers shouldEqual List(
      (StatusCode.Conflict, "manufacturing-already-exists"),
      (StatusCode.NotFound, "not-found"),
      (StatusCode.Conflict, "manufacturing-id-mismatch"),
    )
    ManufacturingHttpApi.failure(ManufacturingError.ManufacturingNotFound, id)._2 shouldEqual ApiError(
      "not-found",
      "La lavorazione richiesta non esiste.",
      List(id.toString),
    )
end WorkHttpFailuresTest
