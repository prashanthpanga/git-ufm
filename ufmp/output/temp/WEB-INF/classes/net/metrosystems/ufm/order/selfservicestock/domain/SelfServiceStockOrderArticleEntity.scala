package net.metrosystems.ufm.order.selfservicestock.domain

import java.lang.{ Boolean => JBoolean }
import java.util.Date

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer

import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.ordermaintenance.stocdist.OMSDCalcRoutine
import net.metrosystems.ufm.ordermaintenance.stocdist.OMSDCalcRoutine
import net.metrosystems.ufm.ordermaintenance.stocdist.OMSDCalcRoutine
import net.metrosystems.ufm.ordermaintenance.stocdist.OMSDCalcRoutine
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDCalcBaseEntity
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDCalcBaseEntity
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDCalcBaseEntity
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDCalcBaseEntity

/**
 * An entity which holds self service stock order  article information.
 */
@serializable
class SelfServiceStockOrderArticleEntity(var sortGroupNumber: Int, var merchGrp: String, var art: Int, var variant: Int, var gebi: Int, var moq: Float, var orderQuantity: Float, var availableQuantity: Float = 0f, var dcNumber: Int, var dcName: String, var cbb: Int = 0, var packagingType: String = "", var assortmentId: Long, var subSysNo: Int = 0, var articleDescription: String = "", var sortText: String = "", var sizeText: String = "", var ordFactor: JBoolean = true, var stockDeliveryDay: Date = null /*stockDeliveryDay is used only for history mode*/ , var salesOrderNumber: Long = 0l) extends StateChange with Serializable {

  /* Prepare the avg object */
  def avg = new ArtVarGeb(art, variant, gebi)

  /**
   * To get the change type of an article.
   */
  override def getChangeType() = {
    this.changeType
  } //end of getChangeType

  def setOrderQuantity(orderQuantityParameter: Float) = {
    if (orderQuantityParameter > 0f) {
      changeType = StateChangeType.UPDATE
    } else {
      changeType = StateChangeType.NONE
    }
    orderQuantity = orderQuantityParameter
  }
  /** To know whether the article is updated by changing any of its childs (Stores) */
  def isArticleUpdated() = (this.changeType == StateChangeType.UPDATE)
  /* To check for supplier communication.*/
  val lbStatus: ListBuffer[String] = new ListBuffer().+=(STATUS_UPD, STATUS_ADD, STATUS_PRE_DEL, STATUS_DAT_UPD)
}//end of OMSDArticleEntity
