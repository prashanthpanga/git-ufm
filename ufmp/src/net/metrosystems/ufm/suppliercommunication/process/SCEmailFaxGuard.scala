package net.metrosystems.ufm.suppliercommunication.process

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import akka.actor.Actor
import akka.actor.ActorRef
import akka.actor.Props
import akka.actor.actorRef2Scala
import net.metrosystems.ufm.suppliercommunication.entity.SCEntity
import net.metrosystems.ufm.suppliercommunication.handlers.SCOperationHandler

sealed trait Command

case class SCEmailFaxInput(scEntites:ListBuffer[SCEntity], docType:Int,  handler: SCOperationHandler) extends Command
case class SCEmailFaxStart(scEntites:ListBuffer[SCEntity], docType:Int, caller: ActorRef, handler: SCOperationHandler) extends Command
case class SCEmailFaxList( scEntity:SCEntity, docType:Int, destination: ActorRef, handler: SCOperationHandler) extends Command

case class SCEmailFaxResult(messages: ListBuffer[String]) extends Command

class SCEmailFaxGuard extends Actor {
  val source = context.actorOf(Props(new SCEmailFaxSource()), "SCEmailFaxSource")
  def receive = {
    case pi: SCEmailFaxInput => {
      source ! SCEmailFaxStart(pi.scEntites,pi.docType,  sender, pi.handler)
    }
  }
  
   override def postStop(){
    log.info("Stoped SCEmailFaxGuard.....")
  }
}