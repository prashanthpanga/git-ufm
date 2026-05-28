package net.metrosystems.ufm.ordermaintenance.stocord.entity

import java.lang.{Boolean => JBoolean}

import scala.annotation.serializable

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType

/**
 * An entity which holds store information.
 */
@serializable
case class OMSOStoreEntity (var _sid : Int
							 ,var hier_lfd: Int = -1
							 ,var _storeName : String
							 ,var _fixed : Boolean
    						     						 
    						 ,var _wishQty1 : Float
    						 ,var _wishQty2 : Float
    						 ,var _wishQty3 : Float
    						 ,var _wishQty4 : Float
    						 
    						 ,var _assQty1  : Float
    						 ,var _assQty2  : Float
    						 ,var _assQty3  : Float
    						 ,var _assQty4  : Float    						 
    						 
    						 ,var _qtyGap   : Float
    						 
    						 ,var tid: Int = -1
    						 ,var tid_lief: Int = -1
    						 
    						 ,var _dcNo : Int
    						 ,var _stOrdNo: Long
    						 ,var stOrdArtId: Int) extends StateChange {
    
  var _wishQty: Float = 0f
  var _assQty: Float = 0f

  def stOrdNum = _stOrdNo
  def stOrdNum_=(i: Long): Unit = {
    _stOrdNo = i
  }

  def dcNo = _dcNo
  def dcNo_=(i: Int): Unit = {
    _dcNo = i
  }

  def sid = _sid
  def sid_=(i: Int): Unit = {
    _sid = i
  }

  def fixed = _fixed
  def fixed_=(b: JBoolean): Unit = {
    _fixed = b
  }

  def storeName = _storeName
  def storeName_=(s: String): Unit = {
    _storeName = s
  }

  def wishQty = _wishQty
  def wishQty_=(f: Float): Unit = {
    _wishQty = f
  }

  def assQty = _assQty
  def assQty_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _assQty = f
  }

  def qtyGap = _qtyGap
  def qtyGap_=(f: Float): Unit = {
    _qtyGap = f
  }

  /**
   * To set the calculation fields related to the store
   */
  def evaluateCalcFields(): Unit = {
    /* To set it for dcs */
    _wishQty = (_wishQty1 + _wishQty2 + _wishQty3 + _wishQty4)
    _assQty = (_assQty1 + _assQty2 + _assQty3 + _assQty4)
    _qtyGap = (_assQty - _wishQty)
  }

  def wishQty1 = _wishQty1
  def wishQty1_=(f: Float): Unit = _wishQty1 = f
  def wishQty2 = _wishQty2
  def wishQty2_=(f: Float): Unit = _wishQty2 = f
  def wishQty3 = _wishQty3
  def wishQty3_=(f: Float): Unit = _wishQty3 = f
  def wishQty4 = _wishQty4
  def wishQty4_=(f: Float): Unit = _wishQty4 = f

  def assQty1 = _assQty1
  def assQty1_=(f: Float): Unit = _assQty1 = f
  def assQty2 = _assQty2
  def assQty2_=(f: Float): Unit = _assQty2 = f
  def assQty3 = _assQty3
  def assQty3_=(f: Float): Unit = _assQty3 = f
  def assQty4 = _assQty4
  def assQty4_=(f: Float): Unit = _assQty4 = f
}//end of class