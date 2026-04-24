package net.metrosystems.ufm.preorderstore.entity

import java.util.Date
import scala.collection.mutable.ListBuffer
/**
 * PreOrderStoreDefinitionEntity hold's the complete definition
 * information under this definition having multiple articles
 * i.e multiple PreOrderStoreArtikelEntity's
 * for PreOrderStore screen this entity is top most one in the hierarchy
 */
case class PreOrderStoreDefinitionEntity(periodId: Long,
                                         salesPeriodFrom: Date,
                                         salesPeriodTo: Date,
                                         capturePeriodFrom: Date,
                                         capturePeriodTo: Date,
                                         cot: String,
                                         currentWeek: Int,
                                         description: String) {
  val artList = new ListBuffer[PreOrderStoreArtikelEntity]()
  private var _status = ""
  private var _isDefArticlesOrderable = false

  def getStatus = _status
  def setStatus_=(value: String): Unit = {
    _status = value
  }

  def getDefArticlesOrerable = _isDefArticlesOrderable
  def setDefArticlesOrerable_=(value: Boolean): Unit = {
    _isDefArticlesOrderable = value
  }
}