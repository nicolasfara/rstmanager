package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.scalajs.js
import scala.scalajs.js.annotation.JSGlobal
import scala.util.Try

/** The Web Crypto API of the browser: `java.util.UUID.randomUUID` is unavailable on Scala.js (it needs `SecureRandom`). */
@js.native
@JSGlobal("crypto")
private[ui] object WebCrypto extends js.Object:
  def randomUUID(): String = js.native

/** UUID helpers of the forms: reading an id typed or picked in a control, and minting a new one (e.g. a manufacturing of a new order). */
object Uuids:

  /** The UUID written in `value`, surrounding blanks ignored; `None` when it is not one (e.g. an empty select). */
  def parse(value: String): Option[UUID] = Try(UUID.fromString(value.trim).nn).toOption

  /** A new random UUID, from the Web Crypto API. */
  def random(): UUID = UUID.fromString(WebCrypto.randomUUID()).nn
