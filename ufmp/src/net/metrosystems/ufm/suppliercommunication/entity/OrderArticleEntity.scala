package net.metrosystems.ufm.suppliercommunication.entity

import java.math.{ BigDecimal, BigInteger }
import scala.reflect._
import scala.collection.JavaConversions._
import java.util.Date
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.suppliercommunication.entity.common.FormaterUtil
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.liftweb.json.JsonParser.DoubleVal
import net.metrosystems.base.web.{ RootApp, RootAppConstants }

@serializable
case class OrderArticleEntity() extends CommonEntity {

  @BeanProperty var supplierName: String = null
  @BeanProperty var supplierArticleNumber: String = null
  @BeanProperty var buyingEAN: BigInteger = null
  @BeanProperty var multiple: Boolean = false
  @BeanProperty var stockType: Boolean = false
  @BeanProperty var orderNumber: BigDecimal = null
  @BeanProperty var emptyArticle: Boolean = false
  @BeanProperty var foreignBuyingPrice: BigDecimal = null
  @BeanProperty var storeName: String = null
  @BeanProperty var moqDC: BigDecimal = null
  @BeanProperty var moq: BigDecimal = null
  @BeanProperty var multipleDC: Boolean = false
  @BeanProperty var storeILNNumber: BigInteger = null
  @BeanProperty var paxd: Boolean = false
  @BeanProperty var actualBuyingPrice: BigDecimal = null //it may be present price
  @BeanProperty var actualQuantity: BigDecimal = null //it may be quantity
  @BeanProperty var storeNumber: BigInteger = null
  @BeanProperty var storeOrderNumber: BigInteger = null
  @BeanProperty var oldForeignBuyingPrice: BigDecimal = null
  @BeanProperty var promotionID: BigInteger = null
  @BeanProperty var articleDescriptionForeign: String = null
  @BeanProperty var variantDescriptionForeign: String = null
  @BeanProperty var bundleDescriptionStringPart: String = null
  @BeanProperty var bundleDescriptionCombined: String = null
  @BeanProperty var combinedAVB: BigInteger = null
  @BeanProperty var articleVariantDescription: String = null
  @BeanProperty var orderArticleID: Long = 0 //it may be preOrderArticleID
  @BeanProperty var orderID: Long = 0 //preOrderID
  @BeanProperty var projectArticleID: Long = 0
  @BeanProperty var totalPreOrderQuantity: BigDecimal = null
  @BeanProperty var distributedQuantity: BigDecimal = null
  @BeanProperty var lockedBy: String = null
  @BeanProperty var country: String = null
  @BeanProperty var newText: String = null
  @BeanProperty var previousOrderQuantity: BigDecimal = null
  @BeanProperty var previousOrderPriceUFM: BigDecimal = null
  @BeanProperty var jobNumber: Int = 0
  @BeanProperty var MRPPrice: BigDecimal = null 
  @BeanProperty var VAT: BigDecimal = null
  @BeanProperty var HSN: String =  null
  @BeanProperty var CGST: BigDecimal = null
  @BeanProperty var SGST: BigDecimal = null
  @BeanProperty var IGST: BigDecimal = null
  @BeanProperty var CESS: BigDecimal = null
  @BeanProperty var storeHierNo:Int=0
  @BeanProperty var storeSid:Int=0
  @BeanProperty var palFactor: String = null
  var artStatus: String = null
  var isDelDayUpdOldRecord = false
  var notifyOrd = false 
  def calculateCombinedAVB(): BigInteger = {
    var artNr: Long = 0
    var varNr: Long = 0
    var bundleNr: Long = 0
    if (articleNumber != 0) artNr = articleNumber.longValue()
    if (variantNumber != 0) varNr = variantNumber.longValue()
    if (bundleNumber != 0) bundleNr = bundleNumber.longValue()
    BigInteger.valueOf(artNr * 1000000 + varNr * 1000 + bundleNr)
  }
  /**Set The Article Number of OrderArticleEntity*/

  def setArticleNumber(p_articleNumber: Integer): Unit = {
    super.setArticleNumber(p_articleNumber)
  }
  /**Set The Variant Number of OrderArticleEntity*/

  def setVariantNumber(p_variantNumber: Integer): Unit = {
    super.setVariantNumber(p_variantNumber)
  }
  /**Set The Bundle Number of OrderArticleEntity*/

  def setBundleNumber(p_bundleNumber: Integer): Unit = {
    super.setBundleNumber(p_bundleNumber)
  }
  /**Set The ArtVarGeb Number of OrderArticleEntity*/

  def avg = ArtVarGeb(articleNumber, variantNumber, bundleNumber)

  /**Get The Bundle Quantity of OrderArticleEntity*/

  def getBundleQuantity(): BigDecimal = {
    var result: BigDecimal = null
    try {
      if (getActualQuantity() != null && getBundleDescriptionIntPart() != 0) {
        result = getActualQuantity().multiply(new BigDecimal(getBundleDescriptionIntPart()))
      }
    } catch {
      case e: NumberFormatException => log.error("Error in getBundleQuantity due to :" ,e)
    }
    result
  }

  /**Get The Old BundleQuantity of OrderArticleEntity*/

  def getOldBundleQuantity(): BigDecimal = {
    var result: BigDecimal = null
    try {
      if (getOldQuantity() != null && getBundleDescriptionIntPart() != 0)
        result = getOldQuantity().multiply(new BigDecimal(getBundleDescriptionIntPart()))
    } catch {
      case e: NumberFormatException =>
        log.error("Error in getOldBundleQuantity due to :" ,e)
    }
    result
  }

  /**Get The Buying Unit Quantity of OrderArticleEntity*/

  def getBuyingUnitQuantity(): Integer = {
    var result: Integer = null
    if (getActualQuantity() != null && getMoq() != null && getMoq() != new BigDecimal(0)) {
      result = (getActualQuantity().divide(getMoq(), BigDecimal.ROUND_DOWN)).intValue()
    }
    result
  }
  def getBuyingUnitQuantityy(): Integer = {
     var result: Integer = null
    try {
     if (getBundleQuantity() != null && getBundleDescriptionIntPart != 1 && getBundleDescriptionIntPart != 0  ) {
      
        result = getBundleQuantity().divide(new BigDecimal(getBundleDescriptionIntPart)).intValue()
     }
     else if (getBundleQuantity() != null && getMoq() != null && getMoq() != new BigDecimal(0)) {
        result = getBundleQuantity().divide(getMoq() /*, BigDecimal.ROUND_DOWN*/ ).intValue() //bugfix 2691
      } 
    } catch {
        case e: ArithmeticException => log.error("getBuyingUnitQuantityByDCMOQ" ,e); result = getActualQuantity().divide(getMoq(), BigDecimal.ROUND_UP).intValue()
      }
    result
  }
  
  def getOldBuyingUnitQuantityy(): BigDecimal = {
    var result: BigDecimal = null
    try {
      if (getOldBundleQuantity() != null && getBundleDescriptionIntPart != 1 && getBundleDescriptionIntPart != 0 ) {
      
        result = getOldBundleQuantity().divide(new BigDecimal(getBundleDescriptionIntPart)) 
     }
    if (getOldBundleQuantity() != null && getMoq() != null && getMoq() != new BigDecimal(0) && (getBundleDescriptionIntPart==1)) {
      
        result = getOldBundleQuantity().divide(getMoq())
    }
      } catch {
        case e: ArithmeticException => log.error("getOldBuyingUnitQuantityByDCMOQ" ,e); result = getOldQuantity().divide(getMoq(), BigDecimal.ROUND_UP)
      }
    result
  }

  /**Get The Buying Unit Quantity B y DCMOQ of OrderArticleEntity*/

  def getBuyingUnitQuantityByDCMOQ(): BigDecimal = {
    var result: BigDecimal = null
    try {
     if (getBundleQuantity() != null && getBundleDescriptionIntPart != 1 && getBundleDescriptionIntPart != 0  ) {
      
        result = getBundleQuantity().divide(new BigDecimal(getBundleDescriptionIntPart)) 
     }
     else if (getBundleQuantity() != null && getMoqDC() != null && getMoqDC() != new BigDecimal(0)) {
        result = getBundleQuantity().divide(getMoqDC() /*, BigDecimal.ROUND_DOWN*/ ) //bugfix 2691
      } 
    } catch {
        case e: ArithmeticException => log.error("getBuyingUnitQuantityByDCMOQ" ,e); result = getActualQuantity().divide(getMoqDC(), BigDecimal.ROUND_UP)
      }
    result
  }

  /**Get The Old BUying Unit Quantity BY DCMOQ of OrderArticleEntity*/

  def getOldBuyingUnitQuantityByDCMOQ(): BigDecimal = {
    var result: BigDecimal = null
    try {
      if (getOldBundleQuantity() != null && getBundleDescriptionIntPart != 1 && getBundleDescriptionIntPart != 0 ) {
      
        result = getOldBundleQuantity().divide(new BigDecimal(getBundleDescriptionIntPart)) 
     }
    if (getOldBundleQuantity() != null && getMoqDC() != null && getMoqDC() != new BigDecimal(0) && (getBundleDescriptionIntPart==1)) {
      
        result = getOldBundleQuantity().divide(getMoqDC())
    }
      } catch {
        case e: ArithmeticException => log.error("getOldBuyingUnitQuantityByDCMOQ" ,e); result = getOldQuantity().divide(getMoqDC(), BigDecimal.ROUND_UP)
      }
    result
  }

  /**Get  The Minimum Order Qunatity and Multiple For print of OrderArticleEntity*/

  def getMinOrderQuantityAndMultipleForPrint(): String = {
    var result: String = null
    if (getMultiple())
      result = getMoq().toString() + "   x"
    else if (getMoq() != null)
      result = getMoq().toString()
    result

  }

  /**Get OrderFactorAND Multiple For Print The Article Number of OrderArticleEntity*/

  def getOrderFactorAndMultipleForPrint(): String = {
    var result: String = null
    if (getMultipleDC() && getMoqDC() != null)
      result = getMoqDC().toString() + "   x"
    else if (getMoqDC() != null)
      result = getMoqDC().toString()
    result
  }

  /**Get Local Order Amount of OrderArticleEntity*/

  def getLocalOrderAmount(): BigDecimal = {
    var result: BigDecimal = null
    if (getBundleQuantity() != null && getActualBuyingPrice() != null) {
      result = getBundleQuantity().multiply(getActualBuyingPrice())
    }
    result
  }

  /**Get Forgein OrderAmount of OrderArticleEntity*/

  def getForeignOrderAmount(): BigDecimal = {
    var result: BigDecimal = null
    if (getBundleQuantity() != null && getForeignBuyingPrice() != null) {
      result = getBundleQuantity().multiply(getForeignBuyingPrice())
    }
    result
  }

  /**Get FormatedBuyingPrice of OrderArticleEntity*/

  def getFormattedBuyingPrice() = FormaterUtil.getFormattedNumberAsString(getActualBuyingPrice(), 2, country)

  /**Get Formated Old and new  Buying Price of	OrderArticleEntity*/
  def getFormattedOldAndNewBuyingPrice(): String = {
    var output = ""
    if (isPriceUpdated) {
      if (notifyOrd && getActualBuyingPrice() != null && getOldBuyingPrice() != null){
        val oldByingPriceText = if(getOldBuyingPrice()  == new BigDecimal(0)) newText + "\n " + " "  else FormaterUtil.getFormattedNumberAsString(getOldBuyingPrice(), 2, country) + "\n " + newText + " " 
        output = oldByingPriceText + FormaterUtil.getFormattedNumberAsString(getActualBuyingPrice(), 2, country)
      }
      else if (getActualBuyingPrice() != null && getOldBuyingPrice() != null)
        output = FormaterUtil.getFormattedNumberAsString(getOldBuyingPrice(), 2, country) + "\n " + newText + " " + FormaterUtil.getFormattedNumberAsString(getActualBuyingPrice(), 2, country)
      else if (getOldBuyingPrice() != null)
        output = FormaterUtil.getFormattedNumberAsString(getOldBuyingPrice(), 2, country)
      else if (notifyOrd && getActualBuyingPrice() != null)
        output = FormaterUtil.getFormattedNumberAsString(getActualBuyingPrice(), 2, country)
      else if (getActualBuyingPrice() != null)
        output = newText + "\n " + " " + FormaterUtil.getFormattedNumberAsString(getActualBuyingPrice(), 2, country)
    } else {
      output = FormaterUtil.getFormattedNumberAsString(getActualBuyingPrice(), 2, country)
    }
    output
  }

  /**Get Formated Forgein Buying Price of OrderArticleEntity*/

  def getFormattedForeignBuyingPrice() = FormaterUtil.getFormattedNumberAsString(getForeignBuyingPrice(), 2, country)

  /**Get Formated Old and New Forgein Buying Price of OrderArticleEntity*/

  def getFormattedOldAndNewForeignBuyingPrice(): String = {
    var output = ""
    if (isPriceUpdated) {
       if (notifyOrd && getForeignBuyingPrice() != null && getOldForeignBuyingPrice() != null){
        val oldForeignByingPriceText = if(getOldForeignBuyingPrice() == new BigDecimal(0)) newText + "\n " + " "  else FormaterUtil.getFormattedNumberAsString(getOldForeignBuyingPrice(), 2, country) + "\n " + newText + " " 
        output = oldForeignByingPriceText + FormaterUtil.getFormattedNumberAsString(getForeignBuyingPrice(), 2, country)
         }
       else if (getForeignBuyingPrice() != null && getOldForeignBuyingPrice() != null)
        output = FormaterUtil.getFormattedNumberAsString(getOldForeignBuyingPrice(), 2, country) + "\n " + newText + " " + FormaterUtil.getFormattedNumberAsString(getForeignBuyingPrice(), 2, country)
      else if (getOldForeignBuyingPrice() != null)
        output = FormaterUtil.getFormattedNumberAsString(getOldForeignBuyingPrice(), 2, country)
      else if (notifyOrd && getForeignBuyingPrice() != null)
        output = FormaterUtil.getFormattedNumberAsString(getForeignBuyingPrice(), 2, country)
      else if (getForeignBuyingPrice() != null){
         output = newText + "\n " + " " + FormaterUtil.getFormattedNumberAsString(getForeignBuyingPrice(), 2, country)
      }
    } else {
      output = FormaterUtil.getFormattedNumberAsString(getForeignBuyingPrice(), 2, country)
    }
    output
  }

  /**Get FormattedQuantity of OrderArticleEntity*/

  def getFormattedQuantity() = FormaterUtil.getFormattedNumberAsString(getActualQuantity(), 2, country)

  /**Get FormattedBundleQuantity of OrderArticleEntity*/

  def getFormattedBundleQuantity() = FormaterUtil.getFormattedNumberAsString(getBundleQuantity(), 2, country)
  

  /**Get Formatted Old and  New BundleQuantity of OrderArticleEntity*/

  def getFormattedOldAndNewBundleQuantity(): String = {
    var output = ""
    if (isQtyUpdated) {
      if (getBundleQuantity() != null && getOldBundleQuantity() != null) {
        if (orderStatus == RootAppConstants.STATUS_DAT_UPD && getBundleQuantity() == getOldBundleQuantity() && (artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED) || artStatus.equalsIgnoreCase("DELETED"))) output = FormaterUtil.getFormattedNumberAsString(getBundleQuantity(), 2, country)
        else
          output = FormaterUtil.getFormattedNumberAsString(getOldBundleQuantity(), 2, country) + "\n " + newText + " " + FormaterUtil.getFormattedNumberAsString(getBundleQuantity(), 2, country)
      } else if (getOldBundleQuantity() != null)
        output = FormaterUtil.getFormattedNumberAsString(getOldBundleQuantity(), 2, country)
      else if (getBundleQuantity() != null && (artStatus != null && (artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED) || (artStatus.equalsIgnoreCase("ADDED")))))
        output = newText + " " + FormaterUtil.getFormattedNumberAsString(getBundleQuantity(), 2, country)
       else if (notifyOrd && getBundleQuantity() != null){
        if(getBundleQuantity() != null && artStatus.equalsIgnoreCase(RootAppConstants.STATUS_NOTIFY_ADD )) output = newText + " " + FormaterUtil.getFormattedNumberAsString(getBundleQuantity(), 2, country)
        else output = FormaterUtil.getFormattedNumberAsString(getBundleQuantity(), 2, country)
       }
      else if (!notifyOrd && getBundleQuantity() != null)
        output = newText + " " + FormaterUtil.getFormattedNumberAsString(getBundleQuantity(), 2, country)
    } else {
      output = FormaterUtil.getFormattedNumberAsString(getBundleQuantity(), 2, country)
    }
    output
  }

  /**Get FormattedBuying Unit Quantity  of OrderArticleEntity*/

  def getFormattedBuyingUnitQuantity() = FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantity(), 2, country)

  /**Get FormattedBuying Unit Quantity By DCMOQ of OrderArticleEntity*/

  def getFormattedBuyingUnitQuantityByDCMOQ() = if(RootApp.expBoxes.equalsIgnoreCase("J") && stockType && isDecimalArticle()){FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantity(), 2, country)}else{FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityByDCMOQ(), 2, country)}

  /**Get Formatted Old and  New  Buying Unit Quantity BY DCMOQ of OrderArticleEntity*/

  def getFormattedOldAndNewBuyingUnitQuantityByDCMOQ(): String = {
    var output = ""
    if(RootApp.expBoxes.equalsIgnoreCase("J") && stockType && isDecimalArticle()){
      if (isQtyUpdated) {
      if (getBuyingUnitQuantityy() != null && getOldBuyingUnitQuantityy() != null) {
        /**
         * In Delivery data update Demand, One record is making ad Pre_del and inserting new record. here due to PRE_DEL status,
         *  in report is shown as 30 deleted 30, which is wrong to correct this additional condition is added
         *
         */
        if (orderStatus == RootAppConstants.STATUS_DAT_UPD && getBuyingUnitQuantityy() == getOldBuyingUnitQuantityy() && (artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED) || artStatus.equalsIgnoreCase("DELETED"))) output = FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityy(), 2, country)
        else output = FormaterUtil.getFormattedNumberAsString(getOldBuyingUnitQuantityy(), 2, country) + "\n " + newText + " " + FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityy(), 2, country)
      } else if (getOldBuyingUnitQuantityy() != null)
        output = FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityy(), 2, country)
      else if (getBuyingUnitQuantityy() != null && (artStatus != null && (artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED) || (artStatus.equalsIgnoreCase("ADDED")))))
        output = newText + " " + FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityy(), 2, country)
        else if (notifyOrd && getBuyingUnitQuantity() != null){
        if(getBuyingUnitQuantityy() != null && artStatus.equalsIgnoreCase(RootAppConstants.STATUS_NOTIFY_ADD ))output = newText + " " + FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityy(), 2, country)
        else output = FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityy(), 2, country)
        }
      else if (!notifyOrd && getBuyingUnitQuantityy() != null)
        output = newText + " " + FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityy(), 2, country)
    } else {
      output = FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityy(), 2, country)
    }
    }else{
    if (isQtyUpdated) {
      if (getBuyingUnitQuantityByDCMOQ() != null && getOldBuyingUnitQuantityByDCMOQ() != null) {
        /**
         * In Delivery data update Demand, One record is making ad Pre_del and inserting new record. here due to PRE_DEL status,
         *  in report is shown as 30 deleted 30, which is wrong to correct this additional condition is added
         *
         */
        if (orderStatus == RootAppConstants.STATUS_DAT_UPD && getBuyingUnitQuantityByDCMOQ() == getOldBuyingUnitQuantityByDCMOQ() && (artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED) || artStatus.equalsIgnoreCase("DELETED"))) output = FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityByDCMOQ(), 2, country)
        else output = FormaterUtil.getFormattedNumberAsString(getOldBuyingUnitQuantityByDCMOQ(), 2, country) + "\n " + newText + " " + FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityByDCMOQ(), 2, country)
      } else if (getOldBuyingUnitQuantityByDCMOQ() != null)
        output = FormaterUtil.getFormattedNumberAsString(getOldBuyingUnitQuantityByDCMOQ(), 2, country)
      else if (getBuyingUnitQuantityByDCMOQ() != null && (artStatus != null && (artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED) || (artStatus.equalsIgnoreCase("ADDED")))))
        output = newText + " " + FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityByDCMOQ(), 2, country)
        else if (notifyOrd && getBuyingUnitQuantityByDCMOQ() != null){
        if(getBuyingUnitQuantityByDCMOQ() != null && artStatus.equalsIgnoreCase(RootAppConstants.STATUS_NOTIFY_ADD ))output = newText + " " + FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityByDCMOQ(), 2, country)
        else output = FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityByDCMOQ(), 2, country)
        }
      else if (!notifyOrd && getBuyingUnitQuantityByDCMOQ() != null)
        output = newText + " " + FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityByDCMOQ(), 2, country)
    } else {
      output = FormaterUtil.getFormattedNumberAsString(getBuyingUnitQuantityByDCMOQ(), 2, country)
    }}
    output
  }

  /**Get FormattedMOQDC of OrderArticleEntity*/

  def getFormattedMOQDC(): String = FormaterUtil.getFormattedNumberAsString(getMoqDC(), 2, country)

  /**Get MultiLanguage Article Description of OrderArticleEntity*/

  def getMultiLanguageArticleDescription(): String = {
    var output = ""
    if (getArticleDescriptionForeign() != null)
      output = getArticleDescription() + "\n " + getArticleDescriptionForeign()
    else
      output = getArticleDescription()
    output
  }

  /**Get MultiLanguage Variant Description of OrderArticleEntity*/

  def getMultiLanguageVariantDescription(): String = {
    var output = ""
    if (getVariantDescriptionForeign() != null)
      output = getVariantDescription() + "\n " + getVariantDescriptionForeign()
    else
      output = getVariantDescription()
    output
  }

  def isQtyUpdated = (artStatus != null && (
    artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_PRE_DEL_UPDATED) || artStatus.equalsIgnoreCase("DELETED") || 
    artStatus.equalsIgnoreCase(RootAppConstants.STATUS_DEL)|| (notifyOrd && (artStatus.equalsIgnoreCase(RootAppConstants.STATUS_NOTIFY) || artStatus.equalsIgnoreCase(RootAppConstants.STATUS_NOTIFY_ADD ) || artStatus.equalsIgnoreCase(RootAppConstants.STATUS_NOTIFY_DEL ) ))||
    artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_ADD_UPDATED) || artStatus.equalsIgnoreCase("ADDED") ||
    artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_QUANTITY_UPDATED) || artStatus.equalsIgnoreCase("UPDATED") || artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PR_QU_UPD)))

  def isPriceUpdated = (artStatus != null && (artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PRE_ORDER_ART_PRICE_UPDATED) || artStatus.equalsIgnoreCase(RootAppConstants.STATUS_PR_QU_UPD) || (notifyOrd &&  artStatus.equalsIgnoreCase(RootAppConstants.STATUS_NOTIFY))))

  /**Set The Article Status of OrderArticleEntity*/

  def setArtStatus(artStatus: String): Unit = {
    this.artStatus = artStatus
  }
  /**Set The Article Status of OrderArticleEntity*/

  def getArtStatus(): String = if (artStatus != null && artStatus == RootAppConstants.STATUS_PR_QU_UPD) "Updated" else artStatus
 def getFormattedMRPPrice()=FormaterUtil.getFormattedNumberAsString(getMRPPrice(),2,country)
  def isDecimalArticle(): Boolean = {
            var isDecimalArt = false
            val mdArts = RootApp.proxyMD.getArticleInfoMap().values.toList
            val enty = mdArts.filter(_.avg==avg)
            if(enty.nonEmpty){if(enty.head.kgpiece==1){isDecimalArt = true }}    
    isDecimalArt
  }
}