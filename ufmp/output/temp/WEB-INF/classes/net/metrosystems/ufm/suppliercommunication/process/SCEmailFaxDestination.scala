package net.metrosystems.ufm.suppliercommunication.process

import scala.collection.mutable.ListBuffer
import akka.actor.Actor
import akka.actor.ActorRef
import akka.actor.actorRef2Scala
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.orderimport.entity.OIEntity
import net.metrosystems.ufm.suppliercommunication.entity.SCEntity
import net.metrosystems.ufm.suppliercommunication.entity.SCEntity


class SCEmailFaxDestination(totalNoOfCycles: Int, sender: ActorRef) extends Actor {

  var messages: ListBuffer[String] = ListBuffer()
  var noOfCycles:Int = 0
  def receive = {
    case ekMsg: SCEmailFaxResult => {
      noOfCycles = noOfCycles + 1
      log.info("totalNoOfCycles:" + totalNoOfCycles  + " Current Cycle:" + noOfCycles)
      messages.++=(ekMsg.messages)
      checkCompleteness()
    }
  }

  def checkCompleteness() {
    if (noOfCycles == totalNoOfCycles) {
      sender ! SCEmailFaxResult(messages)
      log.info("EMAIL/FAX process finished for............." + sender.getClass().getName())
      context.stop(self)
    }
  }
  
  override def postStop(){
    log.info("Stoped SCEmailFaxDestination.....")
  }
  
}