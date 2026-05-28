package net.metrosystems.ufm.stockorder.entity

import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log

@serializable
case class StkOrdReportDisplayEntity() extends Persistable[StkOrdReportDisplayEntity] {
  val serialVersionUID = 1L

  var _sg: String = ""
  var _artNr: Int = 0
  var _varNr: Int = 0
  var _gebiNr: Int = 0
  var _subsys: Int = 0
  var _artDesc: String = ""

  var _dc: Int = 0
  var _ordQty: Float = 0f

  var _sortText: String = ""
  var _sizeText: String = ""
  var _cbb: String = ""
  var _merchandiseGroup: String = ""
  var _assortment: String = ""
  var _salesBundleQuantity: Float = 0f

  var _minSalesBundle: Float = 0f;
  var _maxSalesBundle: Float = 0f;
  
  var _minBuyingBundle: Float = 0f;
  var _maxBuyingBundle: Float = 0f;
  
  var _salesBundleQty1: Float = 0f
  var _salesBundleQty2: Float = 0f
  var _salesBundleQty3: Float = 0f
  var _salesBundleQty4: Float = 0f
  var _salesBundleQty5: Float = 0f
  var _salesBundleQty6: Float = 0f
  var _salesBundleQty7: Float = 0f
  var _salesBundleQty8: Float = 0f
  var _salesBundleQty9: Float = 0f
  var _salesBundleQty10: Float = 0f
  var _salesBundleQty11: Float = 0f
  var _salesBundleQty12: Float = 0f
  var _salesBundleQty13: Float = 0f
  var _salesBundleQty14: Float = 0f
  var _salesBundleQty15: Float = 0f
  var _salesBundleQty16: Float = 0f
  var _salesBundleQty17: Float = 0f
  var _salesBundleQty18: Float = 0f
  var _salesBundleQty19: Float = 0f
  var _salesBundleQty20: Float = 0f
  var _salesBundleQty21: Float = 0f
  var _salesBundleQty22: Float = 0f
  var _salesBundleQty23: Float = 0f
  var _salesBundleQty24: Float = 0f
  var _salesBundleQty25: Float = 0f
  var _salesBundleQty26: Float = 0f
  var _salesBundleQty27: Float = 0f
  var _salesBundleQty28: Float = 0f
  var _salesBundleQty29: Float = 0f
  var _salesBundleQty30: Float = 0f
  var _salesBundleQty31: Float = 0f
  var _salesBundleQty32: Float = 0f
  var _salesBundleQty33: Float = 0f
  var _salesBundleQty34: Float = 0f
  var _salesBundleQty35: Float = 0f
  var _salesBundleQty36: Float = 0f

  var _buyingBundleQty1: Float = 0f
  var _buyingBundleQty2: Float = 0f
  var _buyingBundleQty3: Float = 0f
  var _buyingBundleQty4: Float = 0f
  var _buyingBundleQty5: Float = 0f
  var _buyingBundleQty6: Float = 0f
  var _buyingBundleQty7: Float = 0f
  var _buyingBundleQty8: Float = 0f
  var _buyingBundleQty9: Float = 0f
  var _buyingBundleQty10: Float = 0f
  var _buyingBundleQty11: Float = 0f
  var _buyingBundleQty12: Float = 0f
  var _buyingBundleQty13: Float = 0f
  var _buyingBundleQty14: Float = 0f
  var _buyingBundleQty15: Float = 0f
  var _buyingBundleQty16: Float = 0f
  var _buyingBundleQty17: Float = 0f
  var _buyingBundleQty18: Float = 0f
  var _buyingBundleQty19: Float = 0f
  var _buyingBundleQty20: Float = 0f
  var _buyingBundleQty21: Float = 0f
  var _buyingBundleQty22: Float = 0f
  var _buyingBundleQty23: Float = 0f
  var _buyingBundleQty24: Float = 0f
  var _buyingBundleQty25: Float = 0f
  var _buyingBundleQty26: Float = 0f
  var _buyingBundleQty27: Float = 0f
  var _buyingBundleQty28: Float = 0f
  var _buyingBundleQty29: Float = 0f
  var _buyingBundleQty30: Float = 0f
  var _buyingBundleQty31: Float = 0f
  var _buyingBundleQty32: Float = 0f
  var _buyingBundleQty33: Float = 0f
  var _buyingBundleQty34: Float = 0f
  var _buyingBundleQty35: Float = 0f
  var _buyingBundleQty36: Float = 0f

  def sg = _sg
  def sg_=(a: String): Unit = {
    _sg = a
  }

  def artNr = _artNr
  def artNr_=(a: Int): Unit = {
    _artNr = a
  }

  def varNr = _varNr
  def varNr_=(a: Int): Unit = {
    _varNr = a
  }

  def gebiNr = _gebiNr
  def gebiNr_=(a: Int): Unit = {
    _gebiNr = a
  }

  def subsys = _subsys
  def subsys_=(a: Int): Unit = {
    _subsys = a
  }

  def artDesc = _artDesc
  def artDesc_=(strArtDesc: String): Unit = {
    _artDesc = strArtDesc
  }
  
  def sortText = _sortText
  def sortText_=(strSortText: String): Unit = {
    _sortText = strSortText
  }
  
  def sizeText = _sizeText
  def sizeText_=(strSizeText: String): Unit = {
    _sizeText = strSizeText
  }
  
  def cbb = _cbb
  def cbb_=(strCbb: String): Unit = {
    _cbb = strCbb
  }
  
  def merchandiseGroup = _merchandiseGroup
  def merchandiseGroup_=(strMerchandiseGroup: String): Unit = {
    _merchandiseGroup = strMerchandiseGroup
  }
  
  def assortment = _assortment
  def assortment_=(strAssortment: String): Unit = {
    _assortment = strAssortment
  }
  
  def salesBundleQuantity = _salesBundleQuantity
  def salesBundleQuantity_=(a: Float): Unit = {
    _salesBundleQuantity = a
  }

  def minSalesBundle = _minSalesBundle
  def minSalesBundle_=(a: Float): Unit = {
    _minSalesBundle = a
  }
  
  def maxSalesBundle = _maxSalesBundle
  def maxSalesBundle_=(a: Float): Unit = {
    _maxSalesBundle = a
  }
  
  def minBuyingBundle = _minBuyingBundle
  def minBuyingBundle_=(a: Float): Unit = {
    _minBuyingBundle = a
  }
  
  def maxBuyingBundle = _maxBuyingBundle
  def maxBuyingBundle_=(a: Float): Unit = {
    _maxBuyingBundle = a
  }
  
  def dc = _dc
  def dc_=(a: Int): Unit = {
    _dc = a
  }

  def ordQty = _ordQty
  def ordQty_=(f: Float): Unit = {
    _ordQty = f
  }

  def salesBundleQty15 = _salesBundleQty15
  def salesBundleQty15_=(f: Float): Unit = {
    _salesBundleQty15 = f
  }

  def salesBundleQty14 = _salesBundleQty14
  def salesBundleQty14_=(f: Float): Unit = {
    _salesBundleQty14 = f
  }

  def salesBundleQty13 = _salesBundleQty13
  def salesBundleQty13_=(f: Float): Unit = {
    _salesBundleQty13 = f
  }

  def salesBundleQty12 = _salesBundleQty12
  def salesBundleQty12_=(f: Float): Unit = {
    _salesBundleQty12 = f
  }

  def salesBundleQty11 = _salesBundleQty11
  def salesBundleQty11_=(f: Float): Unit = {
    _salesBundleQty11 = f
  }

  def salesBundleQty10 = _salesBundleQty10
  def salesBundleQty10_=(f: Float): Unit = {
    _salesBundleQty10 = f
  }

  def salesBundleQty9 = _salesBundleQty9
  def salesBundleQty9_=(f: Float): Unit = {
    _salesBundleQty9 = f
  }

  def salesBundleQty8 = _salesBundleQty8
  def salesBundleQty8_=(f: Float): Unit = {
    _salesBundleQty8 = f
  }

  def salesBundleQty7 = _salesBundleQty7
  def salesBundleQty7_=(f: Float): Unit = {
    _salesBundleQty7 = f
  }

  def salesBundleQty6 = _salesBundleQty6
  def salesBundleQty6_=(f: Float): Unit = {
    _salesBundleQty6 = f
  }

  def salesBundleQty5 = _salesBundleQty5
  def salesBundleQty5_=(f: Float): Unit = {
    _salesBundleQty5 = f
  }

  def salesBundleQty4 = _salesBundleQty4
  def salesBundleQty4_=(f: Float): Unit = {
    _salesBundleQty4 = f
  }

  def salesBundleQty3 = _salesBundleQty3
  def salesBundleQty3_=(f: Float): Unit = {
    _salesBundleQty3 = f
  }

  def salesBundleQty2 = _salesBundleQty2
  def salesBundleQty2_=(f: Float): Unit = {
    _salesBundleQty2 = f
  }

  def salesBundleQty1 = _salesBundleQty1
  def salesBundleQty1_=(f: Float): Unit = {
    _salesBundleQty1 = f
  }

  def salesBundleQty16 = _salesBundleQty16
  def salesBundleQty16_=(f: Float): Unit = {
    _salesBundleQty16 = f
  }

  def salesBundleQty17 = _salesBundleQty17
  def salesBundleQty17_=(f: Float): Unit = {
    _salesBundleQty17 = f
  }

  def salesBundleQty18 = _salesBundleQty18
  def salesBundleQty18_=(f: Float): Unit = {
    _salesBundleQty18 = f
  }

  def salesBundleQty19 = _salesBundleQty19
  def salesBundleQty19_=(f: Float): Unit = {
    _salesBundleQty19 = f
  }

  def salesBundleQty20 = _salesBundleQty20
  def salesBundleQty20_=(f: Float): Unit = {
    _salesBundleQty20 = f
  }

  def salesBundleQty21 = _salesBundleQty21
  def salesBundleQty21_=(f: Float): Unit = {
    _salesBundleQty21 = f
  }

  def salesBundleQty22 = _salesBundleQty22
  def salesBundleQty22_=(f: Float): Unit = {
    _salesBundleQty22 = f
  }

  def salesBundleQty23 = _salesBundleQty23
  def salesBundleQty23_=(f: Float): Unit = {
    _salesBundleQty23 = f
  }

  def salesBundleQty24 = _salesBundleQty24
  def salesBundleQty24_=(f: Float): Unit = {
    _salesBundleQty24 = f
  }

  def salesBundleQty25 = _salesBundleQty25
  def salesBundleQty25_=(f: Float): Unit = {
    _salesBundleQty25 = f
  }

  def salesBundleQty26 = _salesBundleQty26
  def salesBundleQty26_=(f: Float): Unit = {
    _salesBundleQty26 = f
  }

  def salesBundleQty27 = _salesBundleQty27
  def salesBundleQty27_=(f: Float): Unit = {
    _salesBundleQty27 = f
  }

  def salesBundleQty28 = _salesBundleQty28
  def salesBundleQty28_=(f: Float): Unit = {
    _salesBundleQty28 = f
  }

  def salesBundleQty29 = _salesBundleQty29
  def salesBundleQty29_=(f: Float): Unit = {
    _salesBundleQty29 = f
  }

  def salesBundleQty30 = _salesBundleQty30
  def salesBundleQty30_=(f: Float): Unit = {
    _salesBundleQty30 = f
  }

  def salesBundleQty31 = _salesBundleQty31
  def salesBundleQty31_=(f: Float): Unit = {
    _salesBundleQty31 = f
  }

  def salesBundleQty32 = _salesBundleQty32
  def salesBundleQty32_=(f: Float): Unit = {
    _salesBundleQty32 = f
  }

  def salesBundleQty33 = _salesBundleQty33
  def salesBundleQty33_=(f: Float): Unit = {
    _salesBundleQty33 = f
  }

  def salesBundleQty34 = _salesBundleQty34
  def salesBundleQty34_=(f: Float): Unit = {
    _salesBundleQty34 = f
  }

  def salesBundleQty35 = _salesBundleQty35
  def salesBundleQty35_=(f: Float): Unit = {
    _salesBundleQty35 = f
  }

  def salesBundleQty36 = _salesBundleQty36
  def salesBundleQty36_=(f: Float): Unit = {
    _salesBundleQty36 = f
  }

  def buyingBundleQty15 = _buyingBundleQty15
  def buyingBundleQty15_=(f: Float): Unit = {
    _buyingBundleQty15 = f
  }

  def buyingBundleQty14 = _buyingBundleQty14
  def buyingBundleQty14_=(f: Float): Unit = {
    _buyingBundleQty14 = f
  }

  def buyingBundleQty13 = _buyingBundleQty13
  def buyingBundleQty13_=(f: Float): Unit = {
    _buyingBundleQty13 = f
  }

  def buyingBundleQty12 = _buyingBundleQty12
  def buyingBundleQty12_=(f: Float): Unit = {
    _buyingBundleQty12 = f
  }

  def buyingBundleQty11 = _buyingBundleQty11
  def buyingBundleQty11_=(f: Float): Unit = {
    _buyingBundleQty11 = f
  }

  def buyingBundleQty10 = _buyingBundleQty10
  def buyingBundleQty10_=(f: Float): Unit = {
    _buyingBundleQty10 = f
  }

  def buyingBundleQty9 = _buyingBundleQty9
  def buyingBundleQty9_=(f: Float): Unit = {
    _buyingBundleQty9 = f
  }

  def buyingBundleQty8 = _buyingBundleQty8
  def buyingBundleQty8_=(f: Float): Unit = {
    _buyingBundleQty8 = f
  }

  def buyingBundleQty7 = _buyingBundleQty7
  def buyingBundleQty7_=(f: Float): Unit = {
    _buyingBundleQty7 = f
  }

  def buyingBundleQty6 = _buyingBundleQty6
  def buyingBundleQty6_=(f: Float): Unit = {
    _buyingBundleQty6 = f
  }

  def buyingBundleQty5 = _buyingBundleQty5
  def buyingBundleQty5_=(f: Float): Unit = {
    _buyingBundleQty5 = f
  }

  def buyingBundleQty4 = _buyingBundleQty4
  def buyingBundleQty4_=(f: Float): Unit = {
    _buyingBundleQty4 = f
  }

  def buyingBundleQty3 = _buyingBundleQty3
  def buyingBundleQty3_=(f: Float): Unit = {
    _buyingBundleQty3 = f
  }

  def buyingBundleQty2 = _buyingBundleQty2
  def buyingBundleQty2_=(f: Float): Unit = {
    _buyingBundleQty2 = f
  }

  def buyingBundleQty1 = _buyingBundleQty1
  def buyingBundleQty1_=(f: Float): Unit = {
    _buyingBundleQty1 = f
  }

  def buyingBundleQty16 = _buyingBundleQty16
  def buyingBundleQty16_=(f: Float): Unit = {
    _buyingBundleQty16 = f
  }

  def buyingBundleQty17 = _buyingBundleQty17
  def buyingBundleQty17_=(f: Float): Unit = {
    _buyingBundleQty17 = f
  }

  def buyingBundleQty18 = _buyingBundleQty18
  def buyingBundleQty18_=(f: Float): Unit = {
    _buyingBundleQty18 = f
  }

  def buyingBundleQty19 = _buyingBundleQty19
  def buyingBundleQty19_=(f: Float): Unit = {
    _buyingBundleQty19 = f
  }

  def buyingBundleQty20 = _buyingBundleQty20
  def buyingBundleQty20_=(f: Float): Unit = {
    _buyingBundleQty20 = f
  }

  def buyingBundleQty21 = _buyingBundleQty21
  def buyingBundleQty21_=(f: Float): Unit = {
    _buyingBundleQty21 = f
  }

  def buyingBundleQty22 = _buyingBundleQty22
  def buyingBundleQty22_=(f: Float): Unit = {
    _buyingBundleQty22 = f
  }

  def buyingBundleQty23 = _buyingBundleQty23
  def buyingBundleQty23_=(f: Float): Unit = {
    _buyingBundleQty23 = f
  }

  def buyingBundleQty24 = _buyingBundleQty24
  def buyingBundleQty24_=(f: Float): Unit = {
    _buyingBundleQty24 = f
  }

  def buyingBundleQty25 = _buyingBundleQty25
  def buyingBundleQty25_=(f: Float): Unit = {
    _buyingBundleQty25 = f
  }

  def buyingBundleQty26 = _buyingBundleQty26
  def buyingBundleQty26_=(f: Float): Unit = {
    _buyingBundleQty26 = f
  }

  def buyingBundleQty27 = _buyingBundleQty27
  def buyingBundleQty27_=(f: Float): Unit = {
    _buyingBundleQty27 = f
  }

  def buyingBundleQty28 = _buyingBundleQty28
  def buyingBundleQty28_=(f: Float): Unit = {
    _buyingBundleQty28 = f
  }

  def buyingBundleQty29 = _buyingBundleQty29
  def buyingBundleQty29_=(f: Float): Unit = {
    _buyingBundleQty29 = f
  }

  def buyingBundleQty30 = _buyingBundleQty30
  def buyingBundleQty30_=(f: Float): Unit = {
    _buyingBundleQty30 = f
  }

  def buyingBundleQty31 = _buyingBundleQty31
  def buyingBundleQty31_=(f: Float): Unit = {
    _buyingBundleQty31 = f
  }

  def buyingBundleQty32 = _buyingBundleQty32
  def buyingBundleQty32_=(f: Float): Unit = {
    _buyingBundleQty32 = f
  }

  def buyingBundleQty33 = _buyingBundleQty33
  def buyingBundleQty33_=(f: Float): Unit = {
    _buyingBundleQty33 = f
  }

  def buyingBundleQty34 = _buyingBundleQty34
  def buyingBundleQty34_=(f: Float): Unit = {
    _buyingBundleQty34 = f
  }

  def buyingBundleQty35 = _buyingBundleQty35
  def buyingBundleQty35_=(f: Float): Unit = {
    _buyingBundleQty35 = f
  }

  def buyingBundleQty36 = _buyingBundleQty36
  def buyingBundleQty36_=(f: Float): Unit = {
    _buyingBundleQty36 = f
  }
  
  def setBuyingAndSellingBundleQuantity(buyingQuantity: Float, sellingQuantity: Float, orderDate: Date) {
    val currentDate = new Date();
    val numberOfDay = DateUtil.daysBetween(orderDate, currentDate)
    numberOfDay match {
      case 1 => {
        salesBundleQty1_=(sellingQuantity)
        buyingBundleQty1_=(buyingQuantity)
      }
      case 2 => {
        salesBundleQty2_=(sellingQuantity)
        buyingBundleQty2_=(buyingQuantity)
      }
      case 3 => {
        salesBundleQty3_=(sellingQuantity)
        buyingBundleQty3_=(buyingQuantity)
      }
      case 4 => {
        salesBundleQty4_=(sellingQuantity)
        buyingBundleQty4_=(buyingQuantity)
      }
      case 5 => {
        salesBundleQty5_=(sellingQuantity)
        buyingBundleQty5_=(buyingQuantity)
      }
      case 6 => {
        salesBundleQty6_=(sellingQuantity)
        buyingBundleQty6_=(buyingQuantity)
      }
      case 7 => {
        salesBundleQty7_=(sellingQuantity)
        buyingBundleQty7_=(buyingQuantity)
      }
      case 8 => {
        salesBundleQty8_=(sellingQuantity)
        buyingBundleQty8_=(buyingQuantity)
      }
      case 9 => {
        salesBundleQty9_=(sellingQuantity)
        buyingBundleQty9_=(buyingQuantity)
      }
      case 10 => {
        salesBundleQty10_=(sellingQuantity)
        buyingBundleQty10_=(buyingQuantity)
      }
      case 11 => {
        salesBundleQty11_=(sellingQuantity)
        buyingBundleQty11_=(buyingQuantity)
      }
      case 12 => {
        salesBundleQty12_=(sellingQuantity)
        buyingBundleQty12_=(buyingQuantity)
      }
      case 13 => {
        salesBundleQty13_=(sellingQuantity)
        buyingBundleQty13_=(buyingQuantity)
      }
      case 14 => {
        salesBundleQty14_=(sellingQuantity)
        buyingBundleQty14_=(buyingQuantity)
      }
      case 15 => {
        salesBundleQty15_=(sellingQuantity)
        buyingBundleQty15_=(buyingQuantity)
      }
      case 16 => {
        salesBundleQty16_=(sellingQuantity)
        buyingBundleQty16_=(buyingQuantity)
      }
      case 17 => {
        salesBundleQty17_=(sellingQuantity)
        buyingBundleQty17_=(buyingQuantity)
      }
      case 18 => {
        salesBundleQty18_=(sellingQuantity)
        buyingBundleQty18_=(buyingQuantity)
      }
      case 19 => {
        salesBundleQty19_=(sellingQuantity)
        buyingBundleQty19_=(buyingQuantity)
      }
      case 20 => {
        salesBundleQty20_=(sellingQuantity)
        buyingBundleQty20_=(buyingQuantity)
      }
      case 21 => {
        salesBundleQty21_=(sellingQuantity)
        buyingBundleQty21_=(buyingQuantity)
      }
      case 22 => {
        salesBundleQty22_=(sellingQuantity)
        buyingBundleQty22_=(buyingQuantity)
      }
      case 23 => {
        salesBundleQty23_=(sellingQuantity)
        buyingBundleQty23_=(buyingQuantity)
      }
      case 24 => {
        salesBundleQty24_=(sellingQuantity)
        buyingBundleQty24_=(buyingQuantity)
      }
      case 25 => {
        salesBundleQty25_=(sellingQuantity)
        buyingBundleQty25_=(buyingQuantity)
      }
      case 26 => {
        salesBundleQty26_=(sellingQuantity)
        buyingBundleQty26_=(buyingQuantity)
      }
      case 27 => {
        salesBundleQty27_=(sellingQuantity)
        buyingBundleQty27_=(buyingQuantity)
      }
      case 28 => {
        salesBundleQty28_=(sellingQuantity)
        buyingBundleQty28_=(buyingQuantity)
      }
      case 29 => {
        salesBundleQty29_=(sellingQuantity)
        buyingBundleQty29_=(buyingQuantity)
      }
      case 30 => {
        salesBundleQty30_=(sellingQuantity)
        buyingBundleQty30_=(buyingQuantity)
      }
      case 31 => {
        salesBundleQty31_=(sellingQuantity)
        buyingBundleQty31_=(buyingQuantity)
      }
      case 32 => {
        salesBundleQty32_=(sellingQuantity)
        buyingBundleQty32_=(buyingQuantity)
      }
      case 33 => {
        salesBundleQty33_=(sellingQuantity)
        buyingBundleQty33_=(buyingQuantity)
      }
      case 34 => {
        salesBundleQty34_=(sellingQuantity)
        buyingBundleQty34_=(buyingQuantity)
      }
      case 35 => {
        salesBundleQty35_=(sellingQuantity)
        buyingBundleQty35_=(buyingQuantity)
      }
      case 36 => {
        salesBundleQty36_=(sellingQuantity)
        buyingBundleQty36_=(buyingQuantity)
      }
      case _ => {
        log.error("Invalid day number for 6 weeks report: " + numberOfDay)
      }
    }
    
    if(minBuyingBundle == 0f || (buyingQuantity < minBuyingBundle && buyingQuantity != 0f)) {
      minBuyingBundle_=(buyingQuantity)
    }
    if(minSalesBundle == 0f || (sellingQuantity < minSalesBundle && sellingQuantity != 0f)) {
      minSalesBundle_=(sellingQuantity)
    }
    
    if(maxBuyingBundle == 0f || (buyingQuantity > maxBuyingBundle && buyingQuantity != 0f)) {
      maxBuyingBundle_=(buyingQuantity)
    }
    if(maxSalesBundle == 0f || (sellingQuantity > maxSalesBundle && sellingQuantity != 0f)) {
      maxSalesBundle_=(sellingQuantity)
    }
  }
  
  val tablename = ""
}//end of class
