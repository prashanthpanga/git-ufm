package net.metrosystems.ufm.common.reports.entity

import java.util.{Date,ArrayList}
import net.metrosystems.base.util.StateChange
import scala.reflect.BeanProperty
import scala.collection.mutable.ListBuffer
import scala.collection.JavaConversions._
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import java.math.BigDecimal 


/**
 * Main reports output entity that is created by report framework
 */
@serializable
case class ReportsRsltEntity(@BeanProperty var articleNumber: Int,
							@BeanProperty var variantNumber: Int,
							@BeanProperty var bundleNumber: Int,
							@BeanProperty var articleDescription: String,
							@BeanProperty var variantDescription: String,
							@BeanProperty var bundleDescription: String,
							@BeanProperty var subsysArticleNumber: Int) extends StateChange {

  @BeanProperty var storeData: java.util.List[ReportsStoreEntity] = null
  
  @BeanProperty var orderDate: Date = null
  @BeanProperty var deliveryDate: Date = null
  @BeanProperty var store: Int = 0
  @BeanProperty var toBeSl: BigDecimal = BigDecimal.ZERO
  @BeanProperty var asIsSl: BigDecimal = BigDecimal.ZERO
  @BeanProperty var supplierNumber: Integer = null
  @BeanProperty var supplierName: String = null
  @BeanProperty var orderNumber: BigDecimal = null
  @BeanProperty var orderType: String = null
  @BeanProperty var packType: String = null
  @BeanProperty var buyingEAN: BigDecimal = null
  @BeanProperty var sumAsIs:  BigDecimal = null
  @BeanProperty var buyingPriceMMS: BigDecimal = null
  @BeanProperty var buyingPriceUFM: BigDecimal = null

  @BeanProperty var totalBoxes: Integer = null
  @BeanProperty var moq: BigDecimal = null
  @BeanProperty var orderFactor: BigDecimal = null
  @BeanProperty var amount: BigDecimal = null

  @BeanProperty var articleVariantDescription: String = ""
  @BeanProperty var projectName: String = ""
  @BeanProperty var articleQuantity: BigDecimal = null
  @BeanProperty var faxStatus: String = ""
  @BeanProperty var exportStore: String = ""
  @BeanProperty var exportMDLS: String = ""
  @BeanProperty var sid: Integer  = null
  @BeanProperty var storeGrName: String  = null
  @BeanProperty var dcNumber: Int = 0
  
  
   /**Get Store Data from ReportsStoreEntity*/
    
  def _getStoreData(): ListBuffer[ReportsStoreEntity] = {
    storeData = getStoreData
    if (storeData == null) {
      storeData = new java.util.ArrayList[ReportsStoreEntity]()
    }
    ListBuffer.empty.++=(storeData.toList)
  }
  
  /**Add Store Data from ReportsStoreEntity*/
  
  def addStoreData(p_storeData: ReportsStoreEntity) {
    if (getStoreData == null)
      storeData = new java.util.ArrayList[ReportsStoreEntity]()
    getStoreData().+=(p_storeData);
  }
  
  /**Set Store Data to Store Data*/
  
  def _setStoreData(p_storeData: ListBuffer[ReportsStoreEntity]) = {
    setStoreData(prepareJavaList(p_storeData.toList))
  }
  
  def avg = ArtVarGeb(articleNumber, variantNumber, bundleNumber)

  def getFormattedDeliveryDate={
    var delDate:String = null
    try {
       if(deliveryDate != null) delDate= RootApp.dateFormat.format(deliveryDate)
      
    } catch {
      case e: NumberFormatException => log.error("Error in formattedDeliveryDate due to :" ,e)
    }
    delDate
  }

  implicit def prepareJavaList(stList: List[ReportsStoreEntity]) =
    seqAsJavaList(stList.map(stEnty => stEnty: ReportsStoreEntity))

}