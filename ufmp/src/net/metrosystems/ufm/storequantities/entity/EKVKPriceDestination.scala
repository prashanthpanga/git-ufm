package net.metrosystems.ufm.storequantities.entity

import akka.actor.Actor
import akka.actor.ActorRef
import scala.collection.immutable.HashMap
import akka.actor.actorRef2Scala
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.UFMLogger.log


class EKVKPriceDestination(noOfLists: Int, sender: ActorRef) extends Actor {
	/*QC22285
	 var ekCounter = 0
	  * 
	  */
  var ekMap: HashMap[ArtVarGeb, Float] = new HashMap()

  var vkCounter = 0
  var vkMap: HashMap[ArtVarGeb, (Float,Float,Float)] = new HashMap()
  
  var hmResult = new HashMap[ArtVarGeb, EKVKPrices]()

  def receive = {
      
    case ekMsg: EKPriceResult => {
     // ekCounter = ekCounter + 1
      ekMap += ekMsg.avg -> ekMsg.ekPrice
      checkCompleteness
      
    }

    case vkMsg: VKPriceResult => {
      vkCounter = vkCounter + 1
      vkMap += vkMsg.avg -> vkMsg.vkPrices 
      checkCompleteness
    }
  }

  def checkCompleteness() {
    if ((vkCounter == noOfLists)) {
      sender ! EKVKPriceResult(vkMap.map(s => s._1 -> EKVKPrices(0, s._2._1, s._2._2, s._2._3)))
      log.info("EK VK Price calculation finished .....................")
      context.stop(self)
    }
  }
}