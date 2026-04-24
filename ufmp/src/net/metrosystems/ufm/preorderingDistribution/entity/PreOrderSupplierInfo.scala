package net.metrosystems.ufm.preorderingDistribution.entity

import net.metrosystems.ufm.common.util.UFMUtils

@serializable
case class PreOrderSupplierInfo(var delDayId:Int, var suppId:Int,var suppNO:Int, var dcNum:Int, var _qty:Float,var _price:Float) {
  
  var suppMoq:Float=0f
  var suppOrderFactor:Boolean=false
  var stateChange:Boolean = false
     /** To get/set the required ordQty1  */
  def qty = UFMUtils.RoundFloat(_qty, 2)
  def qty_=(value: Float): Unit = {
      _qty = value
  }
  
  def price = UFMUtils.RoundFloat(_price, 4)
  def price_=(value: Float): Unit = {
      _price = value
  }

}