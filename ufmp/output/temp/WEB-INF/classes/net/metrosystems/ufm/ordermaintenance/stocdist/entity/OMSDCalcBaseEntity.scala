package net.metrosystems.ufm.ordermaintenance.stocdist.entity

import net.metrosystems.base.persistence.Persistable
import java.util.Date
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.common.calc.CalcDistributionEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.ListBuffer
import scala.math.{abs}
import java.lang.{Boolean => JBoolean}

@serializable
case class OMSDCalcBaseEntity (
              var avg         : ArtVarGeb
            , var currDistQty : Float = 0f  
            , var remQty      : Float 
            , var moq         : Float	
			      , var ordFactor   : JBoolean
            , var stLi: ListBuffer[OMSDStoreEntity]
            ,var isPreferredSt:Boolean=false
            ,var isDistributionKey:Boolean = false) {
val stDistQty = (stLi.foldLeft(0f)(_+_.distQty))
  
  /* true - if the additional qty needs to distribute to the stores */
  def isPushDist():Boolean = currDistQty > stDistQty
  
  /* true - if the additional qty needs to deduct form the stores */
  def isPullDist():Boolean = currDistQty < stDistQty  
  
  val maxDist = (remQty + stDistQty)
  
  val changedQty = abs(currDistQty - stDistQty)
  
  val shareQty   = moq//(changedQty/moq)
}