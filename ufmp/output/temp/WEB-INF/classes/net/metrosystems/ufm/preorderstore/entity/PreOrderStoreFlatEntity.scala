package net.metrosystems.ufm.preorderstore.entity

import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb

/**
 * PreOrderStoreFlatEntity hold's data getting from db
 * for user i/p
 */
case class PreOrderStoreFlatEntity(salesPeriodId: Long,
                                   artId: Long,
                                   delDayId: Long,
                                   storeId: Long,
                                   salesPeriodFrom: Date,
                                   salesPeriodTo: Date,
                                   capturePeriodFrom: Date,
                                   capturePeriodTo: Date,
                                   cot: String,
                                   currentWeek: Int,
                                   dcNr: Int,
                                   hier_lfd: Int,
                                   projectId: Long,
                                   artNr: Int,
                                   varNr: Int,
                                   gebiNr: Int,
                                   storeQty: Float,
                                   delDay: Date,
                                   salesDay: Date,
                                   specialPr: Float,
                                   buyingPr: Float,
                                   comment: String) {

  private var _description = ""
  
  private var _stores: String = ""
  
  private var _projType: Int = _
  
  def getStores = _stores
  def setStores_=(value: String): Unit = {
    _stores = value
  }

  /*
   * setters & getters
   * */
  def getDescription = _description
  def setDescription_=(value: String): Unit = {
    _description = value
  }
  
  def getProjType = _projType
  def setProjType_=(value: Int): Unit = {
    _projType = value
  }

  val avg = ArtVarGeb(artNr, varNr, gebiNr)

}