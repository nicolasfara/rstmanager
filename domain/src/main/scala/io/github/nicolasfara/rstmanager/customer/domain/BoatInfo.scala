package io.github.nicolasfara.rstmanager.customer.domain

import io.github.nicolasfara.rstmanager.TextInput

/**
 * Optional boat details attached to a customer record.
 *
 * @param model
 *   Boat model.
 * @param name
 *   Boat name.
 * @param berth
 *   Berth assigned to the boat.
 * @param port
 *   Port where the boat is moored.
 */
final case class BoatInfo(
    model: Option[String],
    name: Option[String],
    berth: Option[String],
    port: Option[String],
) derives CanEqual

object BoatInfo:
  /** Boat details with every field unset. */
  val empty: BoatInfo = BoatInfo(None, None, None, None)

  /** Builds `BoatInfo` from raw optional values, discarding blank strings. */
  def createBoatInfo(model: Option[String], name: Option[String], berth: Option[String], port: Option[String]): BoatInfo =
    BoatInfo(TextInput.normalized(model), TextInput.normalized(name), TextInput.normalized(berth), TextInput.normalized(port))
