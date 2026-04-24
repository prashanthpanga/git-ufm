package net.metrosystems.ufm.suppliercommunication.process

import java.util.Date

import scala.annotation.serializable

import akka.actor.Actor
import akka.actor.Props
import akka.actor.actorRef2Scala
import akka.routing.RoundRobinRouter
import net.metrosystems.base.util.UFMLogger.log



class SCEmailFaxSource() extends Actor {

  // Here the LIMIT is set as 15 that means 15 actors that means we have that no times 2 - one for EK one for VK ...
  //The limit should be in such a way that 10 connections are left for others 
 
  val LIMIT = 3 //if(maxConnections > minConnections) ((maxConnections - minConnections) ).toInt else 2  // EK price fetching removed (QC22285) 
   
  val scWorkers = context.actorOf(Props[SCEmailFaxActor].withRouter(RoundRobinRouter(nrOfInstances = LIMIT)), "SCEmailFaxActor")
  def receive = {
    case ps: SCEmailFaxStart => {
      val destination = context.actorOf(Props(new SCEmailFaxDestination(ps.scEntites.size, ps.caller)), "OIProcessDestination" + ps.handler.filterEnty.userID + (new Date().getTime().toString))
      ps.scEntites.foreach(scEntity => {
        val sliceInput = SCEmailFaxList(scEntity, ps.docType,destination, ps.handler)
        //val scWorkers =  context.actorOf(Props[SCEmailFaxActor])
        scWorkers ! sliceInput
      })
    }
    case _ => log.info("received unspec. message :-(")
  }
   override def postStop(){
    log.info("Stoped SCEmailFaxSource.....")
  }
}