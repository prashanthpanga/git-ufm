package net.metrosystems.ufm.preordering.entity

import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import scala.annotation.serializable
import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.ListBuffer
import java.lang.{Boolean => JBoolean}

@serializable
case class PreOrderArticleEntity(
  var artNo: Int,
  var varNo: Int,
  var gebiNo: Int,
  var artDesc: String,
  var _specialPrice: BigDecimal,
  var _buyingPrice: BigDecimal,
  var _comment: String = "",
   var _targetQty: BigDecimal = 0.0,
  var selected: Boolean = false,
  var _supNo: Int = 0) extends StateChange {
  
  var _maxCheck:JBoolean=false
  
  private var _moq: Float = 0f

  private var _moqFactor = false 
  
  
  def specialPrice = _specialPrice
  def specialPrice_=(f: BigDecimal): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _specialPrice = f
  }

  def buyingPrice = _buyingPrice
  def buyingPrice_=(f: BigDecimal): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _buyingPrice = f
  }
  
  def comment = _comment
  def comment_=(f: String): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _comment =f
  }

  def avg = new ArtVarGeb(artNo, varNo, gebiNo)
  var pro_id = 0L
  var pro_avg_id = 0L
  var VK_GEBI_NR: Int = 0
  var pro_art_xd_id: Int = 0
  var proj_xd_id: Int = 0
  var ArtStatus = ""
  var puar: Int = 0
  var userID = ""
  var storeGroupID: Option[Int] = None
  var storeGroupName: String = ""
  var assortType: Int = 0
  var saAssortExpStatus: Int = 0
  var isFromPreorder:Boolean =true
  
  var BUC: Int = 0
  var filterEntySupNo: String = ""
  var filterEntySupName: String = ""
  var store_sales_from: java.util.Date = null
  var store_sales_to: java.util.Date = null
  var store_capture_from: java.util.Date = null
  var store_capture_to: java.util.Date = null
  var storeList = new ListBuffer[String]()
  var moq = 1
  var flag = false
 
  var ordDate = new Date
  
  
   
  def supNo = _supNo
  def supNo_=(f: Int): Unit = {
    if(pro_avg_id!=0)
    setChangeType(StateChangeType.UPDATE)
    _supNo = f
  }
  
  
  def targetQty = _targetQty
  def targetQty_=(f: BigDecimal): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _targetQty = f
  }
  
 def maxCheck = _maxCheck
  def maxCheck_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _maxCheck = b
    }
  
  def getMOQ = _moq
  def setMOQ_=(value: Float): Unit = {
    _moq = value
  }
  
  def getMOQFactor = _moqFactor
  def setMOQFactor_=(value: Boolean): Unit = {
    _moqFactor = value
  } 
}