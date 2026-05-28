package net.metrosystems.ufm.preorderstore.entity

import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
/**
 * PreOrderStoreDelDayEntity hold's the info about
 * sales & delivery dates information under having store info
 */
case class PreOrderStoreDelDayEntity(avg: ArtVarGeb,
                                     articleId: Long,
                                     delDayId: Long,
                                     salesDay: Date,
                                     delDay: Date,
                                     private var _qty: Float) extends StateChange {

  val storeList: ListBuffer[PreOrderStoreInfoEntity] = ListBuffer[PreOrderStoreInfoEntity]()

  private var _projType: Int = _
  
  /*
  * setters & getters
  * */
  def getQty = _qty
  def setQty_=(value: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _qty = value
  }
  
   
  def getProjType = _projType
  def setProjType_=(value: Int): Unit = {
    _projType = value
  } 
  
  var tabIndexValue = 0
}