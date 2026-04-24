package net.metrosystems.ufm.preorderstore.entity

import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.DateUtil

/**
 * PreOrderStoreArtikelEntity for storing the
 * article level information
 * under each article have multiple PreOrderStoreDelDayEntity's
 */
case class PreOrderStoreArtikelEntity(salesPeriodId: Long,
                                      articleId: Long,
                                      artNr: Int,
                                      varNr: Int,
                                      gebiNr: Int,
                                      projectId: Long,
                                      specialPr: Float,
                                      buyingPr: Float,
                                      remLimit:Float,
                                      comment: String) extends StateChange {

  var avg = ArtVarGeb(artNr, varNr, gebiNr)

  val delDaysList: ListBuffer[PreOrderStoreDelDayEntity] = ListBuffer[PreOrderStoreDelDayEntity]()

  val hierLfdList: ListBuffer[String] = ListBuffer[String]()

  private var _moq: Float = 0f

  private var _moqFactor = false

  private var _pt: String = ""

  private var _artDesc: String = ""

  private var _buyingBdlQty: Float = 0f
  
  private var _projType: Int = _

  /*
  * Setter & Getters
  * */
  def getArtDesc = _artDesc
  def setArtDesc_=(value: String): Unit = {
    _artDesc = value
  }

  def getMOQ = _moq
  def setMOQ_=(value: Float): Unit = {
    _moq = value
  }

  def getPT = _pt
  def setPT_=(value: String): Unit = {
    _pt = value
  }

  def getMOQFactor = _moqFactor
  def setMOQFactor_=(value: Boolean): Unit = {
    _moqFactor = value
  }

  def getBuyingBdlQty = _buyingBdlQty
  def setBuyingBdlQty_=(value: Float): Unit = {
    _buyingBdlQty = value
  }
  
  def getProjType = _projType
  def setProjType_=(value: Int): Unit = {
    _projType = value
  }

}