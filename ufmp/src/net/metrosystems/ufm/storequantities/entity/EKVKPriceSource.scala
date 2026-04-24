package net.metrosystems.ufm.storequantities.entity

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
import net.metrosystems.ufm.storequantities.entity.EKVKPriceSource.{maxConnections, minConnections}

// if for any reason we need to pass a filter criteria, we can use it here ... 

case object DoShutdown
case class DBUnreachable

object EKVKPriceSource {
  var maxConnections = RootApp.maxConnections.toInt
  val minConnections = RootAppConstants.MIN_CONNECTIONS
}

class EKVKPriceSource() extends Actor {

  // Here the LIMIT is set as 15 that means 15 actors that means we have that no times 2 - one for EK one for VK ...
  //The limit should be in such a way that 10 connections are left for others
  val LIMIT = if(maxConnections > minConnections) ((maxConnections - minConnections) ).toInt else 2  // EK price fetching removed (QC22285) 
  //EK and VK Price child actors which will be created in RoundRabin fashion and updates the result to EKPriceResult and VKPriceResult
 /*QC22285 
  val ekWorkers = context.actorOf(Props[EkPriceActor].withRouter(RoundRobinRouter(nrOfInstances = LIMIT)), "EkPriceActor")
  */
  val vkWorkers = context.actorOf(Props[VkPriceActor].withRouter(RoundRobinRouter(nrOfInstances = LIMIT)), "VkPriceActor")
  def receive = {
    case startMsg: EKVKPriceStart => {
      val completeList = List() //getList(startMsg.filter)
      //This is the destination Actor which will collect the data and updates the individual results.
      //The user id and time stamp is added to be used by multiple users
      val destination = context.actorOf(
        Props(new EKVKPriceDestination(startMsg.hmInput.size, startMsg.caller)), "EKVKPriceDestination"+startMsg.userId+(new Date().getTime().toString))
      for (avg <- startMsg.hmInput) {
        val msg = EKVKPriceSingle(startMsg.params, avg._2, destination)
        //ekWorkers ! msg
        vkWorkers ! msg
      }
    }
    case _ => log.info("received unspec. message :-(")
  }
}