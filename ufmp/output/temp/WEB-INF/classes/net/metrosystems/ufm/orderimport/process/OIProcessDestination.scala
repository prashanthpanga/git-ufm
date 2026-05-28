package net.metrosystems.ufm.orderimport.process

import akka.actor.Actor
import akka.actor.ActorRef
import scala.collection.immutable.HashMap
import akka.actor.actorRef2Scala
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.orderimport.entity.OIEntity


class OIProcessDestination(totalNoOfCycles: Int, sender: ActorRef) extends Actor {

  var liResult: ListBuffer[OIEntity] = ListBuffer()
  var noOfCycles:Int = 0
  def receive = {
    case ekMsg: OIProcessResult => {
      noOfCycles = noOfCycles + 1
      
      log.debug("totalNoOfCycles:" + totalNoOfCycles  + " Current Cycle:" + noOfCycles)
      log.debug("result" + (noOfCycles <= totalNoOfCycles))
      
      liResult.appendAll(ekMsg.liResult)
      
      checkCompleteness(ekMsg.liResult)
    }
  }

  def checkCompleteness(liProcessed: ListBuffer[OIEntity]) {
    if (noOfCycles == totalNoOfCycles) {
      sender ! OIProcessResult(liResult)
      log.info("Validation process finished ............." + sender.getClass().getName())
      context.stop(self)
    }
  }
}