package net.metrosystems.ufm.common.webservice.OBU

import akka.actor.Actor


case object StartExpService
case object StartSalesUpdateService
case object StartFinalAllocationQtyUpdate
class OBUWishExportActor extends Actor {

  def receive: Receive = {
    case StartExpService => new OBUWishExport().startWishExport()
    case StartSalesUpdateService => new OBUWishExport().startSalesInfoUpdate()
    case StartFinalAllocationQtyUpdate => new OBUWishExport().startFinalQtyUpdated()
    case _               =>
  }

}