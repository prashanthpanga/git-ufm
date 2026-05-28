package net.metrosystems.ufm.orderimport.process

import scala.annotation.serializable

import akka.actor.Actor
import akka.actor.actorRef2Scala
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb

class OIProcessActor extends Actor {
  implicit val ec = RootApp.system.dispatcher

  def receive = {
    case pli: OIProcessList => {
      
      pli.validation.doValidation(pli.liInput)
      
      pli.liInput.filter(_.liErrorCode.size > 0).foreach(art => {
        log.debug("Article:" + art.art + " Error Codes:" + art.liErrorCode) 
      })
      
      pli.destination ! OIProcessResult(pli.liInput)
    }

    case _ => log.info(" got in OIProcessActor an unspec message") 
  }
}