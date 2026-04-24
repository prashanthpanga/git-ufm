package net.metrosystems.ufm.orderimport.process

import akka.actor.Actor
import akka.actor.Props
import akka.actor.ActorRef
import akka.actor.actorRef2Scala
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.orderimport.entity.{OIFilterEntity, OIEntity}
import scala.collection.mutable.ListBuffer
import java.sql.Connection
import net.metrosystems.ufm.orderimport.OIValidation

sealed trait Command

case class OIProcessInput(liInput: ListBuffer[OIEntity], liSliceInput: ListBuffer[(Int, Int)], validation: OIValidation) extends Command
case class OIProcessStart(liInput: ListBuffer[OIEntity], liSliceInput: ListBuffer[(Int, Int)], caller: ActorRef, validation: OIValidation) extends Command
case class OIProcessList( liInput: ListBuffer[OIEntity], destination: ActorRef, validation: OIValidation) extends Command

case class OIProcessResult(liResult: ListBuffer[OIEntity]) extends Command

class OIProcessGuard extends Actor {
  val source = context.actorOf(Props(new OIProcessSource()), "OIProcessSource")
  def receive = {
    case pi: OIProcessInput => {
      source ! OIProcessStart(pi.liInput, pi.liSliceInput, sender, pi.validation)
    }
  }
}