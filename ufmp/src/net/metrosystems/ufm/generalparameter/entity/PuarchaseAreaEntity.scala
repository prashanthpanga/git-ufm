package net.metrosystems.ufm.generalparameter.entity

import java.lang.{Boolean => JBoolean}

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.{StateChange, StateChangeType}

@serializable 
case class PuarchaseAreaEntity (
		var _id: Option[Int] = None
  , var _puar: Int  
  , var _bubpToCB: JBoolean  
  , var _spToMD: JBoolean  
  , var _nfpValidForDC: JBoolean 
  , var _excluDCStore: JBoolean 
  , var _orderSchema: JBoolean  
  , var _stockOrderPerlTime: Int  
  , var _copyPeriodSupplier: Int 
  , var _quantityValues: Int 
  , var _holdMdlsExp: JBoolean
  , var _emailLOV : String
  , var _considerOnlyGre:JBoolean
  ,var _mdlsPrice:JBoolean
  , var _EmailCheck:JBoolean
  ,var _FaxCheck:JBoolean
  ,var _PdfCheck:JBoolean
  ,var _emailDrop:JBoolean
  ,var _FaxDrop:JBoolean
  ,var _PdfDrop:JBoolean
  , var cutOffTimes: ListBuffer[PuarCutOffTimeEntity] = new ListBuffer()
  , var canEdit: JBoolean = false) extends StateChange {
	
  var _isSelect: String = "BUBP"
  var _considerType4Display:JBoolean=false
  
  var _splitDist:JBoolean=false
  var _storeTour1:JBoolean=false
  var _storeTour2:JBoolean=false
  var _storeTour3:JBoolean=false
  var _storeTour4:JBoolean=false
  var _sqsReleaseMode:JBoolean=true
  var _cfaToSg:JBoolean=false
  var _dsdSuppWhitelist:JBoolean=false
  var _updatePrice:JBoolean=true
  var _sqsBoxCap:JBoolean=false
  var _sortTextCheck:String =""
  var _shrinkageStockType:String = ""
  var _shrinkagePriceType:String = ""
  
  private var _distributionKey: JBoolean = _
  private var _articleExchangeSearchType: String = RootAppConstants.DESC
  private var _autoArticleExchangeSearchType: String =  RootAppConstants.NO
  private var _mandAsstCode4Store:String =""
  private var _mand4StoreType: String = RootAppConstants.ASSCD
  private var _mandValue4Store:String =""
  
   def mandAsstCode4Store = _mandAsstCode4Store
  def mandAsstCode4Store_=(name: String): Unit = {
    if (_id != null && name!=""){
      setChangeType(StateChangeType.UPDATE)
    }
    _mandAsstCode4Store = name
  }
  
  def mandValue4Store = _mandValue4Store
  def mandValue4Store_=(name: String): Unit = {
    if (_id != null && name!=""){
      setChangeType(StateChangeType.UPDATE)
    }
    _mandValue4Store = name
  }

  def getDistributionKey = _distributionKey
  def setDistributionKey_=(value: JBoolean): Unit = {
    if (_id != null)
      setChangeType(StateChangeType.UPDATE)
    _distributionKey = value
  }
       
	def puar = _puar
	def puar_=(i: Int): Unit = {
		setChangeType(StateChangeType.UPDATE)
		_puar = i
	}
	
	def bubpToCB = _bubpToCB
	def bubpToCB_=(b: JBoolean) : Unit = {
		setChangeType(StateChangeType.UPDATE)
		_bubpToCB = b
	}
    
  /*UFM-457: BUBP Permanent Maintenance*/
  var _bubpPerm : JBoolean = false
  def getbubpPerm = _bubpPerm
  def setbubpPerm_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _bubpPerm = b
  }  
  
  def spToMD = _spToMD
  def spToMD_=(b: JBoolean) : Unit = {
  	setChangeType(StateChangeType.UPDATE)
		_spToMD = b
	}
  
  def nfpValidForDC = _nfpValidForDC
  def nfpValidForDC_=(b: JBoolean) : Unit = {
  	setChangeType(StateChangeType.UPDATE)
		_nfpValidForDC = b
	}
  
  def excluDCStore = _excluDCStore
  def excluDCStore_=(b: JBoolean) : Unit = {
  	setChangeType(StateChangeType.UPDATE)
		_excluDCStore = b
	}
  
  def holdMdlsExp = _holdMdlsExp
  def holdMdlsExp_=(b: JBoolean) : Unit = {
  	setChangeType(StateChangeType.UPDATE)
		_holdMdlsExp = b
	}
  
  def orderSchema = _orderSchema  
  def orderSchema_=(b: JBoolean) : Unit = {
  	setChangeType(StateChangeType.UPDATE)
		_orderSchema = b
	}
  
  def considerOnlyGre = _considerOnlyGre
  def considerOnlyGre_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _considerOnlyGre = b
  }
  
  
  
  def mdlsPrice = _mdlsPrice
  def mdlsPrice_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _mdlsPrice = b
  }
  
  def stockOrderPerlTime = _stockOrderPerlTime
  def stockOrderPerlTime_=(i: Int): Unit = {
  	setChangeType(StateChangeType.UPDATE)
		_stockOrderPerlTime = i
	}
  
  def copyPeriodSupplier = _copyPeriodSupplier
  def copyPeriodSupplier_=(i: Int): Unit = {
  	setChangeType(StateChangeType.UPDATE)
		_copyPeriodSupplier = i
	}
  
  def quantityValues = _quantityValues
  def quantityValues_=(i: Int): Unit = {
  	setChangeType(StateChangeType.UPDATE)
		_quantityValues = i
	}	

    
  /**
   * To know whether any new chaild is added.
   */
  def isChaildAdded() : Boolean = {
  	var isAdded = false
  	for(chaild <- cutOffTimes) {
  		if(chaild.getChangeType == StateChangeType.ADD) {
  			isAdded = true
  			return isAdded
  		}
  	}
  	
  	isAdded
  }//end of isChaildUpdated  


  
   def emailLOV = _emailLOV
  def emailLOV_=(s: String): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _emailLOV = s
  } 
  def EmailCheck = _EmailCheck  
  def EmailCheck_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _EmailCheck = b
  }
  
  def FaxCheck = _FaxCheck  
  def FaxCheck_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _FaxCheck = b
  }
   def PdfCheck = _PdfCheck  
  def PdfCheck_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _PdfCheck = b
  }
   def emailDrop = _emailDrop  
  def emailDrop_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _emailDrop = b
  }
    def FaxDrop = _FaxDrop  
  def FaxDrop_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _FaxDrop = b
  }
    def PdfDrop = _PdfDrop  
  def PdfDrop_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _PdfDrop = b
  }
    
   def mand4StoreType = _mand4StoreType
  def mand4StoreType_=(name: String): Unit = {
    if (_id != null)
      setChangeType(StateChangeType.UPDATE)
    _mand4StoreType = name
   }
    
  def articleExchangeSearchTyp = _articleExchangeSearchType
  def articleExchangeSearchTyp_=(name: String): Unit = {
    if (_id != null)
      setChangeType(StateChangeType.UPDATE)
    _articleExchangeSearchType = name
  }

  def autoArticleExchangeSearchTyp = _autoArticleExchangeSearchType
  def autoArticleExchangeSearchType_=(name: String): Unit = {
    if (_id != null)
      setChangeType(StateChangeType.UPDATE)
    _autoArticleExchangeSearchType = name
  }
  
  def isSelect = _isSelect
  def isSelect_=(name: String): Unit = {  
    if(_id!=null)
    setChangeType(StateChangeType.UPDATE)    
    _isSelect = name
  }
  def considerType4Display = _considerType4Display
  def considerType4Display_=(b: JBoolean): Unit = {
    if (_id != null)
      setChangeType(StateChangeType.UPDATE)
    _considerType4Display = b
  }
  /**
   * To know whether any chaild is update.
   */
  def isChaildUpdated() : Boolean = {
  	var isUpdated = false
  	for(chaild <- cutOffTimes) {
  		if(chaild.getChangeType == StateChangeType.UPDATE) {
  			isUpdated = true
  			return isUpdated
  		}
  	}
  	
  	isUpdated
  }//end of isChaildUpdated  
  
  def splitDist = _splitDist
  def splitDist_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _splitDist = b
  }
  
   def storeTour1 = _storeTour1
  def storeTour1_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _storeTour1 = b
  }
   
    def storeTour2 = _storeTour2
  def storeTour2_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _storeTour2 = b
  }
    
    def storeTour3 = _storeTour3
  def storeTour3_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _storeTour3 = b
    }
   
    def storeTour4 = _storeTour4
  def storeTour4_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _storeTour4 = b
    }
    
    def sqsReleaseMode = _sqsReleaseMode
  def sqsReleaseMode_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _sqsReleaseMode = b
    }
    
    def cfaToSg = _cfaToSg
  def cfaToSg_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _cfaToSg = b
    }
    def dsdSuppWhitelist = _dsdSuppWhitelist
  def dsdSuppWhitelist_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _dsdSuppWhitelist = b
    }
    
    def updatePrice = _updatePrice
  def updatePrice_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _updatePrice = b
    }
    
     def sqsBoxCap = _sqsBoxCap
  def sqsBoxCap_=(b: JBoolean) : Unit = {
    setChangeType(StateChangeType.UPDATE)
    _sqsBoxCap = b
    }
     
    def sortTextCheck = _sortTextCheck
  def sortTextCheck_=(s: String): Unit = {
   setChangeType(StateChangeType.UPDATE)
    _sortTextCheck = s
  }
    
     def shrinkageStockType = _shrinkageStockType
  def shrinkageStockType_=(s: String): Unit = {
   setChangeType(StateChangeType.UPDATE)
    _shrinkageStockType = s
  }
    
    def shrinkagePriceType = _shrinkagePriceType
  def shrinkagePriceType_=(s: String): Unit = {
   setChangeType(StateChangeType.UPDATE)
    _shrinkagePriceType = s
  }
     
}//end of PuarchaseAreaEntity