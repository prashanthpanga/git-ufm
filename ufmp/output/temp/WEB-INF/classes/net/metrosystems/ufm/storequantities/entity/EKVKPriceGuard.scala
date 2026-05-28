package net.metrosystems.ufm.storequantities.entity

import akka.actor.Actor
import akka.actor.Props
import akka.actor.ActorRef
import akka.actor.actorRef2Scala
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.immutable.HashMap

sealed trait Command
// to start hole Process
case class EKVKPriceInput(params: StoreQtySelectedFilterEntity, hmInput: HashMap[ArtVarGeb, StoreQtyArticleEntity], userId: String) extends Command
//to start Sourceing - forwards the caller
case class EKVKPriceStart(params: StoreQtySelectedFilterEntity, hmInput: HashMap[ArtVarGeb, StoreQtyArticleEntity], caller: ActorRef, userId: String) extends Command
//to transfer work to the workers
case class EKVKPriceSingle(params: StoreQtySelectedFilterEntity, sqaEntity: StoreQtyArticleEntity, destination: ActorRef) extends Command

case class EKPriceResult(avg: ArtVarGeb, ekPrice: Float) extends Command

case class VKPriceResult(avg: ArtVarGeb, vkPrices: (Float, Float, Float)) extends Command

case class EKVKPriceResult(hmSqa: HashMap[ArtVarGeb, EKVKPrices]) extends Command

case class EKVKPrices(ekPrice: Float, vkSellPrice: Float, vkSellPriceDD1: Float, vkSellPriceDD2: Float)

/*
 * This is start point for the EKVK prices actor hierarchy, this will call EKVKPriceSource which will 
 * call the child Actors to compute the price and the computed price is updated to EKVKPriceResult
 * and sent to the caller. 
 */

class EKVKPriceGuard extends Actor {

  val source = context.actorOf(Props(new EKVKPriceSource()), "EKVKPriceSource")

  def receive = {

    case ds: EKVKPriceInput => {
      source ! EKVKPriceStart(ds.params, ds.hmInput, sender, ds.userId)
    }
  }
}