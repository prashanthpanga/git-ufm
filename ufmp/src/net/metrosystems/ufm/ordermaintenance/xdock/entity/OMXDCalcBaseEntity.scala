package net.metrosystems.ufm.ordermaintenance.xdock.entity

import java.lang.{Boolean => JBoolean}

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.math.abs

import net.metrosystems.ufm.common.calc.ArtVarGeb

@serializable
case class OMXDCalcBaseEntity (
              var avg         : ArtVarGeb
            , var ordQty : Float = 0f  
            , var remQty      : Float 
            , var dcMoq         : Float	
			, var dcOrdFactor   : JBoolean
			, var suppMoq         : Float	
			, var suppOrdFactor   : JBoolean
            , var stLi: ListBuffer[OMXDStoreEntity]
             ,var isPreferredSt:Boolean = false
             ,var isDistributionKey:Boolean = false) {
  val stDistQty = (stLi.foldLeft(0f)(_+_.distQty))
  
  /* true - if the additional qty needs to distribute to the stores */
  def isPushDist():Boolean = ordQty > stDistQty
  
  /* true - if the additional qty needs to deduct form the stores */
  def isPullDist():Boolean = ordQty < stDistQty  
  
  val changedQty = abs(ordQty - stDistQty)
  
  val shareQty = dcMoq 
  
  var roundedValue = 0f  //will be used for st calculation and this respects both dc and supp moq value. 
  
  /* There is no restriction on max distribution.
     val maxDist = (remQty + stDistQty) */
}//end of OMXDCalcBaseEntity