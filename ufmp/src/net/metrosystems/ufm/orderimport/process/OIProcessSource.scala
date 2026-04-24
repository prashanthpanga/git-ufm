package net.metrosystems.ufm.orderimport.process

import java.util.Date
import akka.actor.Actor
import akka.actor.ActorRef
import akka.actor.Props
import akka.actor.actorRef2Scala
import akka.routing.RoundRobinRouter
import akka.dispatch.Dispatchers
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.calc.ArtVarGeb

// if for any reason we need to pass a filter criteria, we can use it here ...  

case object DoShutdown
case class DBUnreachable

object EKVKPriceSource {
  //var maxConnections = RootApp.maxConnections.toInt
  //val minConnections = RootAppConstants.MIN_CONNECTIONS
}

class OIProcessSource() extends Actor {

  // Here the LIMIT is set as 15 that means 15 actors that means we have that no times 2 - one for EK one for VK ...
  //The limit should be in such a way that 10 connections are left for others 
  val LIMIT = 2 //if(maxConnections > minConnections) ((maxConnections - minConnections) ).toInt else 2  // EK price fetching removed (QC22285) 
   
  val vkWorkers = context.actorOf(Props[OIProcessActor].withRouter(RoundRobinRouter(nrOfInstances = LIMIT)), "OIProcessActor")
  def receive = {
    case ps: OIProcessStart => {
      println("Start the process here.")
      val destination = context.actorOf(Props(new OIProcessDestination(ps.liSliceInput.size, ps.caller)), "OIProcessDestination" + ps.validation.userId + (new Date().getTime().toString))
      
      ps.liSliceInput.foreach(slice => {
        val sliceInput = OIProcessList(ps.liInput.slice(slice._1, (slice._2 + 1)), destination, ps.validation)
        vkWorkers ! sliceInput
      })
    }
    case _ => log.info("received unspec. message :-(")
  }
}