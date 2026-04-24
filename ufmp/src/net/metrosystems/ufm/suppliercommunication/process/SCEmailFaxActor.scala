package net.metrosystems.ufm.suppliercommunication.process

import scala.annotation.serializable

import akka.actor.Actor
import akka.actor.actorRef2Scala
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb

class SCEmailFaxActor extends Actor {
  def receive = {
    case pli: SCEmailFaxList => {
     log.info(" Start of EAMIL/FAX process for supplier: "+ pli.scEntity.supNo + " Actor reference : "+  context.self.path) 
    val mesgs =   pli.handler.sendEmailFaxToSupplier(pli.scEntity, pli.docType)
      log.info(" END of EAMIL/FAX process for supplier: "+ pli.scEntity.supNo + " Actor reference : "+  context.self.path) 
      pli.destination ! SCEmailFaxResult(mesgs)
    }

    case _ => log.info(" got in SCEmailFaxActor an unspec message") 
  }
}