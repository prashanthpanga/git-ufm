package net.metrosystems.ufm.stockassignment.entity
import net.metrosystems.base.persistence.Persistable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChangeType
import java.lang.{Boolean => JBoolean}
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.calc.CalcBaseEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.calc.CalcDistributionEntity
import net.metrosystems.ufm.common.calc.CalcStoreEntity
import net.metrosystems.ufm.common.calc.CalcRoutine
import java.util.Date
import net.metrosystems.ufm.common.calc.CalcOrderEntity
import net.metrosystems.ufm.common.calc.CalcStoreBaseEntity
import scala.collection.immutable.HashMap
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootApp
import scala.math.{ abs, pow, round }

@serializable
case class StockAssignArticleEntity (var projArtId: Int
            , var _sortgroup: Int          
			, var _artNo: Int
			, var _varNo: Int
			, var _varDesc : String
			, var _bundleNo : Int
			, var _subSysNo: Int
			, var _articleDesc : String
			, var _sortText: String
      , var _fullsortText: String
			, var _sizeText: String
			, var _cbb : Int			
			, var _wishQty : Float 
			, var _assQty  : Float
			, var _quantityGap  : Float
			, var _remQty  : Float
			, var _pushQty : Float
			, var tid: Int = -1
			, var dcEntities: ListBuffer[StockAssignDCEntity] = new ListBuffer()			
			) extends Persistable[StockAssignArticleEntity] with StateChange { 
  
	val ARTICLE = "ARTICLE"
	val DC      = "DC"
	val STORE   = "STORE"
	var dbActQty = 0f
  var _ufmStock  : Float = 0f
  var kgPiece : Int      = 0 
  var _wishQtyTemp = 0f
  var _assQtyTemp :Float = 0f
  var boxDisplay = false
  //var pushThroughSupplier = 0
  
 
  var isIBCChanged:Boolean=false
  var boxDisplayCheck = if(this.boxDisplay && this.dcEntities.head.orderFactor == true && this.kgPiece == 1)true else false
  
  var _IBCheck:Boolean=false
def getIBCheck = _IBCheck
  def setIBCheck_=(value: Boolean): Unit = {
    if (merchGrp != "") {
      setChangeType(StateChangeType.UPDATE)
      isIBCChanged = true
    }
    _IBCheck = value
  }
		
	/* STAS to STOC required for this article can be decided by using this attribute*/  
	var _stocOrdReq = false  
	def stocOrdReq = _stocOrdReq
	def stocOrdReq_=(b: JBoolean): Unit = {
		_stocOrdReq = b
	}
  /** To get/set the required merchGrp  */
  var isNegativeRemStockExist = false
  def negativeRemStock = isNegativeRemStockExist
  def negativeRemStock_=(b: JBoolean): Unit = {
    isNegativeRemStockExist = b
  }
	  // from in memoryh data
	private var _merchGrp   :String=""
	private var _isSelected = false
	def avg = new ArtVarGeb(artNo, varNo, bundleNo)
	
  val tablename ="ZB_BESTELLUNG_BKZ"
  private var _tmpExAllocate = 0f
  private var _reqPerc = 0f
  
  /* To decide whether this article is a part of 
   * article exchange either as parent or chaild */
  var isArtExchange = false
  var isFromRecalc = false
  var isExchangeDone = false  
   def sperrStatus ()={if (dcEntities.filter(_.sperrStatus <2).isEmpty) 2 else 0}
    
  def getKgPiece = kgPiece
  def setKgPiece_= (value: Int): Unit = {   
    kgPiece = value
  }
  
	def tmpExAllocate =  _tmpExAllocate
	def tmpExAllocate_=(f: Float): Unit = {		
		_tmpExAllocate = f
	}   

    def reqPerc =  _reqPerc
  def reqPerc__=(f: Float): Unit = {   
    _reqPerc = f
  }   

  	
	def sortgroup = _sortgroup
	def sortgroup_=(i: Int): Unit = {		
		_sortgroup = i
	}

	
    def artNo =  _artNo
    def artno_=(i: Int): Unit = {       
        _artNo = i
    }	
    /** To get/set the required merchGrp  */
    def merchGrp  = _merchGrp 
  def merchGrp_=(K: String): Unit = {   
    _merchGrp = K
  } 
	
	def varNo  =  _varNo
	def varno_=(i: Int): Unit = {		
		_varNo = i
	}
	
	def varDesc =  _varDesc
	def varDesc_=(s: String): Unit = {		
		_varDesc = s
	}
	
	def bundleNo =  _bundleNo
	def bundleNo_=(i: Int): Unit = {		
		_bundleNo = i
	}
	
	def subSysNo =  _subSysNo
	def subSysNo_=(i: Int): Unit = {		
		_subSysNo = i
	}
	
	def articleDesc =  _articleDesc
	def articleDesc_=(s: String): Unit = {		
		_articleDesc = s
	}
	
	def sortText =  _sortText
	def sortText_=(s: String): Unit = {		
		_sortText = s
	}
  
  def fullsortText =  _fullsortText
  def fullsortText_=(s: String): Unit = {   
    _fullsortText = s
  }
	
	def sizeText =  _sizeText
	def sizeText_=(s: String): Unit = {		
		_sizeText = s
	}
	
	def cbb =  _cbb
	def cbb_=(i: Int): Unit = {		
		_cbb = i
	}
	
	def wishQty =  _wishQty
	def wishQty_=(f: Float): Unit = {		
		_wishQty = f
	}
	
	def assQty =  _assQty
	def assQty_=(f: Float): Unit = {		
		setChangeType(StateChangeType.UPDATE)
		_assQty = f		
	}
  def wishQtyTemp = _wishQtyTemp 
  def wishQtyTemp_=(f: Float): Unit = {
    //setChangeType(StateChangeType.UPDATE)
    _wishQtyTemp = f
  }
  
  def assQtyTemp =  _assQtyTemp
  def assQtyTemp_=(f: Float): Unit = {    
    setChangeType(StateChangeType.UPDATE)
    _assQtyTemp = f   
  }
	
	def quantityGap =  _quantityGap
	def quantityGap_=(f: Float): Unit = {		
		_quantityGap = f
	}
	
	def remQty =  _remQty
	def remQty_=(f: Float): Unit = {		
		_remQty = f
	}
  
  def ufmStock =  _ufmStock
  def ufmStock_=(f: Float): Unit = {    
    _ufmStock = f
  }
	
	def pushQty = _pushQty
	def pushQty_=(f: Float): Unit = {		
		_pushQty = f
	}
	
	/**
   * To know whether any new chaild/dc is added.
   * @return true - if added, false otherwise.
   */
  def isDCAdded() : Boolean = (dcEntities.view.filter(_.getChangeType == StateChangeType.ADD).size > 0)
		
	/**
   * To know whether any chaild/dc is updated or not.
   * @return true - if updated, false otherwise.
   */
  def isDCUpdated() : Boolean = (dcEntities.view.filter(_.getChangeType == StateChangeType.UPDATE).size > 0)
  
  /**
   * To know whether any new chaild/store is added.
   * @return true - if added, false otherwise.
   */
  def isStoreAdded() : Boolean = {
    var isAdded = false
  	dcEntities.foreach( ele => {
  		isAdded = (ele.stEntities.view.filter(_.getChangeType == StateChangeType.ADD).size > 0)
  		if(isAdded) return isAdded
  	})  	
    isAdded
  }//end of isStoreAdded.
		
  /**
   * To know whether any chaild/Store is updated or not.
   * @return true - if updated, false otherwise.
   */
  def isStoreUpdated() : Boolean = {  	
    var isUpdated = false
  	dcEntities.foreach( ele => {
  		isUpdated = (ele.stEntities.view.filter(_.getChangeType == StateChangeType.UPDATE).size > 0)
  		if(isUpdated) return isUpdated
  	})  	
  	isUpdated  	  
  }//end of isStoreUpdated
  
  
  /**
   * To set the change type of each store, this is happened when oreders are changed and go to store view panel.
   */
  def setStoreUpdateStatus() : Unit = {  	  	
  	dcEntities.foreach( dcEle => { dcEle.stEntities.foreach(_.setChangeType(StateChangeType.UPDATE)) })  	  	  	  
  }//end of isStoreUpdated
  
  /**
   * To know whether any chaild/Store is updated or not.
   * @return true - if store calc is required, false otherwise.
   * Note:- This will be used when the orders are changed in stock details dialog
   */
  def isStoreCaclRequired() : Boolean = {  	
  	var isCalcReq = false
  	dcEntities.foreach( dcEle => { if(dcEle.isCalcRequired) isCalcReq = true })  	
  	isCalcReq  	  
  }//end of isStoreUpdated
  
  /** To know whether the article is updated by changing any of its childs (DCs or Stores) */
  def isArtleUpdated() = (this.changeType == StateChangeType.UPDATE ||  isDCUpdated || isStoreUpdated) 
  	
  /* To know whether the article is selected or not in add article dialog*/
  def isSelected = _isSelected
	def isSelected_=(b: JBoolean): Unit = {		
		_isSelected = b
	}  
    
  /**
   * To set the calculation field values, initially.
   */
  def evaluateCalcFields(): Unit = {
  	/* First set the calc fields for dcs, as store are placed in dc level */	  	
		dcEntities.foreach(_.evaluateCalcFields)
		
  	/* To set it for article, level */
  	_wishQty  = dcEntities.foldLeft(0f)(_+_.wishQty)  
    _assQty   =  dcEntities.foldLeft(0f)(_+_.assQty)
		_remQty   = dcEntities.foldLeft(0f)(_+_.remQty)
    _ufmStock = dcEntities.foldLeft(0f)(_+_.ufmStock)
				
		if(dcEntities.filter(_._quantityGap < 0).size > 0) {
			/* Negetive qty gaps are there, so we need to sumup only negetive values and show it in article with red traffic light */
			_quantityGap = dcEntities.filter(_._quantityGap < 0).foldLeft(0f)(_+_._quantityGap)			
		} else {
			/* All are positive qty gaps, so sumup all positive values and show it in article with green traffic light */
			_quantityGap = dcEntities.foldLeft(0f)(_+_._quantityGap)
		}				
  }//end of initializeCalcFields
  
  
  /**
   * To set the change type to None for the parent as well as for all its childs (both dc and store lists)
   * Generally this will be used when you save individual article entity.
   */
  def doResetChangeType(): Unit = {
  	this.resetChangeType
  	dcEntities.foreach(_.doResetChangeType)  	  
  }
  	 
  /* This method is override to know if any of the childs of an article is changed,
   * then the article status will be given as UPDATE */
  override def getChangeType():StateChangeType.Value = {
  	if(this.changeType == StateChangeType.ADD) {
  		//do nothing 
  	} else if(this.isArtleUpdated()) this.changeType = StateChangeType.UPDATE  	
  	changeType 
  }//end of getChangeType
        
  /**
   * To get the CalcBaseEntity for an article which will be used to send as a parameter for calc routine.
   */    
  def getCalcParamEntity(isForStore:Boolean = false,reqPerc:Float=0f): CalcBaseEntity = {  	
  	var lbCalcDistEnty = ListBuffer[CalcDistributionEntity]()  	
  	dcEntities.foreach(dcEnty => {
  		/* Prepare List For Stores, First */
  		var lbCalcStEnty = ListBuffer[CalcStoreEntity]()
  		for(stEnty <- dcEnty.stEntities) {
       
  			if(isForStore) {
  				/* Only update stores will be added */
  				if(stEnty.getChangeType == StateChangeType.UPDATE) lbCalcStEnty.append(getCalcStoreEnty(stEnty))  				
  			} else {
  				lbCalcStEnty.append(getCalcStoreEnty(stEnty))
  			}
  		}//end of st for.
  		
  		var lbCaclOrderEnty = ListBuffer[CalcOrderEntity]() 
  		for(ordEnty <- dcEnty.orderList) {
        if(ordEnty.getChangeType != StateChangeType.DELETE && ordEnty.isSelected) {
          lbCaclOrderEnty.append(CalcOrderEntity(ordEnty.ordNo, ordEnty.delDate,
            ordEnty.ordQty, ordEnty.distQty,ordEnty.phyQty, 0f, 0, dcEnty.dcno))
        } 
      }//end of order list for.
  		
  		var hmCalcOrdStMap = new HashMap[Long, List[CalcStoreBaseEntity]]()
  		for((ordId, lbSpEnty) <- dcEnty.ordStMap) {
  			var lbCaclStBaseEnty = new ListBuffer[CalcStoreBaseEntity]()  			
  			lbSpEnty.foreach(spEnty => lbCaclStBaseEnty.append(CalcStoreBaseEntity(spEnty.storeId, spEnty.dist1, spEnty.dist2, spEnty.dist3, spEnty.dist4)))  			
  			hmCalcOrdStMap.+=(ordId.toLong -> lbCaclStBaseEnty.toList)
  		}//end of for.
  		val dcRemQty = reqPerc > 0 match {
        case true =>   dcEnty.orderList.map(ele=> if(ele.remStock()<=0)0 else UFMUtils.roundQtyToMoqBasedonPerc(ele.remStock(), dcEnty.moq, dcEnty.orderFactor, reqPerc))
          .foldLeft(0f)(_ +_)
          /*UFM-342 Misbehaving Recalc all button in the STAS screen*/
        case false => dcEnty.orderList.filter(_.remStock() > 0).foldLeft(0f)(_+_.remStock())
      }
  		val cdEnty = CalcDistributionEntity(0, dcEnty.dcno, dcEnty.moq, dcEnty.orderFactor, dcEnty.wishQty, dcEnty.assQty, dcRemQty, 
  				                                       Some(lbCaclOrderEnty.toList), Some(lbCalcStEnty.toList), hmCalcOrdStMap, dcEnty.isCalcRequired)
  		  		
  		/* Prepare the list of DCs, Next */
  		lbCalcDistEnty.append(cdEnty)
  	})
    val artRemQty = reqPerc > 0 match {
        case true =>   lbCalcDistEnty.foldLeft(0f)(_ +_.remQty)
        /*UFM-342 Misbehaving Recalc all button in the STAS screen*/
        case false => dcEntities.flatMap(_.orderList).filter(_.remStock() > 0).foldLeft(0f)(_+_.remStock())
      }
  	val enty = CalcBaseEntity(avg, new Date(), wishQty, assQty, artRemQty, lbCalcDistEnty.toList)
  	enty.isFromRecalc = isFromRecalc
  	enty
  }//end of getCalcParamEntity
    
  /**
   * To get the CalcBaseEntity for a given dc which will be used to send as a parameter for calc routine.
   * This CalcBaseEntity will contain only one dc information which has given as a parameter.
   */
  def getDCCalcParamEntity(dcNo: Int): CalcBaseEntity = {  	
  	var lbCalcDistEnty = ListBuffer[CalcDistributionEntity]() 
  	
  	/* To get the required CalcDistributionEntity for a given dc number */
  	dcEntities.filter(_.dcno == dcNo).foreach(dcEnty => {
  		/* Prepare List For Stores, First */
  		var lbCalcStEnty = ListBuffer[CalcStoreEntity]()
  		for(stEnty <- dcEnty.stEntities) {  			  			
  			lbCalcStEnty.append(getCalcStoreEnty(stEnty))
  		}//end of st for.
  		
  		var lbCaclOrderEnty = ListBuffer[CalcOrderEntity]() 
  		for(ordEnty <- dcEnty.orderList) {
  			if(ordEnty.getChangeType != StateChangeType.DELETE && ordEnty.isSelected) {
  				lbCaclOrderEnty.append(CalcOrderEntity(ordEnty.ordNo, ordEnty.delDate, ordEnty.ordQty, ordEnty.distQty, ordEnty.phyQty, 0f, 0, dcEnty.dcno))
  			} 
  		}//end of order list for.
  		
  		var hmCalcOrdStMap = new HashMap[Long, List[CalcStoreBaseEntity]]()
  		for((ordId, lbSpEnty) <- dcEnty.ordStMap) {
  			var lbCaclStBaseEnty = new ListBuffer[CalcStoreBaseEntity]()  			
  			lbSpEnty.foreach(spEnty => lbCaclStBaseEnty.append(CalcStoreBaseEntity(spEnty.storeId, spEnty.dist1, spEnty.dist2, spEnty.dist3, spEnty.dist4)))  			
  			hmCalcOrdStMap.+=(ordId.toLong -> lbCaclStBaseEnty.toList)
  		}//end of for.
  		
  		val dcRemQty = reqPerc > 0 match {
        case true =>   dcEnty.orderList.map(ele=> if(ele.remStock()<=0)0 else UFMUtils.roundQtyToMoqBasedonPerc(ele.remStock(), dcEnty.moq, dcEnty.orderFactor, reqPerc))
          .foldLeft(0f)(_ +_)
     //     UFM-342 Misbehaving Recalc all button in the STAS screen
        case false => dcEnty.orderList.filter(_.remStock() > 0).foldLeft(0f)(_+_.remStock())
      }
  		  		  		
  		lbCalcDistEnty.append(CalcDistributionEntity(0, dcEnty.dcno, dcEnty.moq, dcEnty.orderFactor, dcEnty.wishQty, dcEnty.assQty, dcRemQty, 
  				                                       Some(lbCaclOrderEnty.toList), Some(lbCalcStEnty.toList), hmCalcOrdStMap))
  	})
  	
  	val artRemQty = reqPerc > 0 match {
        case true =>   lbCalcDistEnty.foldLeft(0f)(_ +_.remQty)
       // UFM-342 Misbehaving Recalc all button in the STAS screen
        case false => dcEntities.flatMap(_.orderList).filter(_.remStock() > 0).foldLeft(0f)(_+_.remStock())
      }
  	  	
  	CalcBaseEntity(avg, new Date(), wishQty, assQty, artRemQty, lbCalcDistEnty.toList)  	
  }//end of getDCCalcParamEntity
  
  /**
   * To get the CalcBaseEntity for modified stores which will be used to send as a parameter for calc routine.
   */
  def getStoreCalcParamEntity: CalcBaseEntity = {  	
  	var lbCalcDistEnty = ListBuffer[CalcDistributionEntity]()  	
  	dcEntities.foreach(dcEnty => {
  		/* Prepare List For Stores, First */
  		var lbCalcStEnty = ListBuffer[CalcStoreEntity]()
  		for(stEnty <- dcEnty.stEntities) { 
  			if(stEnty.getChangeType == StateChangeType.UPDATE) {
  				lbCalcStEnty.append(getCalcStoreEnty(stEnty))
  			}  			
  		}//end of st for.
  		
  		var lbCaclOrderEnty = ListBuffer[CalcOrderEntity]() 
  		for(ordEnty <- dcEnty.orderList) {
  			if(ordEnty.getChangeType != StateChangeType.DELETE && ordEnty.isSelected) {
  				lbCaclOrderEnty.append(CalcOrderEntity(ordEnty.ordNo, ordEnty.delDate, ordEnty.ordQty, ordEnty.distQty, ordEnty.phyQty, 0f, 0, dcEnty.dcno))
  			} 
  		}//end of order list for.
  		
  		var hmCalcOrdStMap = new HashMap[Long, List[CalcStoreBaseEntity]]()
  		for((ordId, lbSpEnty) <- dcEnty.ordStMap) {
  			var lbCaclStBaseEnty = new ListBuffer[CalcStoreBaseEntity]()  			
  			lbSpEnty.foreach(spEnty => lbCaclStBaseEnty.append(CalcStoreBaseEntity(spEnty.storeId, spEnty.dist1, spEnty.dist2, spEnty.dist3, spEnty.dist4)))  			
  			hmCalcOrdStMap.+=(ordId.toLong -> lbCaclStBaseEnty.toList)
  		}//end of for.
  		  		  		
  		val cdEnty = CalcDistributionEntity(0, dcEnty.dcno, dcEnty.moq, dcEnty.orderFactor, dcEnty.wishQty, dcEnty.assQty, dcEnty.remQty, 
  				                                       Some(lbCaclOrderEnty.toList), Some(lbCalcStEnty.toList), hmCalcOrdStMap)  		  		
  		/* Prepare the list of DCs, Next */
  		lbCalcDistEnty.append(cdEnty)
  	})
  	CalcBaseEntity(avg, new Date(), wishQty, assQty, remQty, lbCalcDistEnty.toList)
  }//end of getCalcParamEntity
  
  /**
   * To execute the calculation routine
   */
  def doRunCalcRoutine(level: String, calcRoutine: CalcRoutine, dcNo: Int = -1,ords4NewToOld:Boolean = false,reqPerc:Float=0f, isAutoExpAllowed: Boolean = false,isFromAutoExport: Boolean = false,isNegativeDistAutoExp: Boolean = false,tourlist:ListBuffer[Boolean]=null,tourmap:Map[Int,(Int,Int,Int,Int)]=null,isFromBBD:Boolean=false,isBoxArtCalCheck:Boolean =false,isArtExchange:Boolean = false,isZeroMoq:Boolean=false): Option[CalcBaseEntity] = {
  	var cbEnty: Option[CalcBaseEntity] = None
    calcRoutine.reqPerc=reqPerc
    
  	level match {
		  case ARTICLE => {		  	
		  	var inputParam = getCalcParamEntity(reqPerc=reqPerc)
		  	log.info(level + " : " + dcNo)		  	
		  	log.info(" INPUT:")
		  	printCalcEntity(inputParam)
		    cbEnty = Some(calcRoutine.doCalcForArticle(inputParam, isAutoExpAllowed,tourlist,tourmap,isNegativeDistAutoExp = isNegativeDistAutoExp , isBoxArtCal = isBoxArtCalCheck, isArtExchange=isArtExchange,isZeroMoq=isZeroMoq))				  	
		  	log.info(" CALCULATED ENTY: ")		
		  	printCalcEntity(cbEnty.get)
		  	doAssignArticleCalcValues(cbEnty.get,isFromAutoExport,isZeroMoq=isZeroMoq)   
		  }
		  case DC => {
		  	var inputParam = getDCCalcParamEntity(dcNo)
		  	log.info(level + " : " + dcNo)		  	
		  	log.info(" INPUT:")
		  	printCalcEntity(inputParam)
		  	cbEnty = Some(calcRoutine.doCalcForDC(inputParam, isAutoExpAllowed,tourlist,tourmap,isFromBBD,isFromAutoExport=isFromAutoExport, isBoxArtCal = isBoxArtCalCheck,isArtExchange=isArtExchange,isZeroMoq=isZeroMoq))  	
		  	log.info(" CALCULATED ENTY: ")		
		  	printCalcEntity(cbEnty.get)		  	
		  	doAssignArticleCalcValues(cbEnty.get,isFromAutoExport) 			  	
		  }
		  case STORE =>	{
		  	var inputParam = getCalcParamEntity(false,reqPerc=reqPerc) //changed on 31st july for calc routine
		  	log.info(level + " : " + dcNo)		  	
		  	log.info(" INPUT:")
		  	printCalcEntity(inputParam)
		  	cbEnty =  Some(calcRoutine.doCalcForStore(inputParam,ords4NewToOld, isAutoExpAllowed,tourlist,tourmap, isBoxArtCal = isBoxArtCalCheck,isZeroMoq=isZeroMoq))		  	
		  	
		  	/* If rem.stock of article is positive and rem.stock of each DC is positive then only it assign the values 
		  	 * to the original entity after calculation */
        //cbEnty.get.distEntity.filter(ele=>remQtyCheck(ele.moq,ele.moqFlag,currIndexArticle.reqPerc,ele.remQty))
		  	if(cbEnty.get.remQty >= 0f && cbEnty.get.distEntity.filter(_.remQty < 0).size <= 0) {
        //if( cbEnty.get.distEntity.filter(ele=>remQtyCheck(ele.moq,ele.moqFlag,reqPerc,ele.remQty)).size <= 0) {
			  	log.info(" CALCULATED ENTY: ")		
			  	printCalcEntity(cbEnty.get)
			  	doAssignArticleCalcValues(cbEnty.get)
		  	} else {
		  		log.info(" Note: CALCULATED ENTY: But not assigned the calculated values to original entity as remQty < 0")		
			  	printCalcEntity(cbEnty.get)
		  	}
		  }
		  case _  => /* Nothing to do */
		}//end of level check.
  	
  	cbEnty
  }//end of doRunCalcRoutine
  
  
   def remQtyCheck(moq:Float,moqFlag:Boolean,reqPerc:Float,remQty:Float):Boolean={
    
    val maxAllowedNegitavieQty = UFMUtils.maxAllowedQtyBasedOnPerc(moq, moqFlag, reqPerc)
    (remQty <= 0 && scala.math.abs(remQty) > maxAllowedNegitavieQty ) 
  }
  /**
   * To execute the calculation routine
   */
  def doRunCalcRoutineForNRS(level: String, calcRoutine: CalcRoutine, dcNo: Int = -1): Option[CalcBaseEntity] = {
  	var cbEnty: Option[CalcBaseEntity] = None
  	level match {		  
		  case STORE =>	{
		  	var inputParam = getDCCalcParamEntity(dcNo)
		  	log.info(level + " : " + dcNo)		  	
		  	log.info(" INPUT:")
		  	printCalcEntity(inputParam)
		  	cbEnty =  Some(calcRoutine.doCalcForStore(inputParam))		  	
		  	if(cbEnty.get.remQty >= 0f) {		  	
			  	log.info(" CALCULATED ENTY: ")		
			  	printCalcEntity(cbEnty.get)
			  	doAssignArticleCalcValues(cbEnty.get)
		  	}
		  }
		  case _  => /* Nothing to do */
		}//end of level check.
  	
  	cbEnty
  }//end of doRunCalcRoutine
  
  /**
   * To reset the values to this article after calculation 
   */
  def doAssignArticleCalcValues(calcBaseEnty: CalcBaseEntity, isFromAutoExport:Boolean =false,isZeroMoq:Boolean =false):Unit = {
  	/* Set article info, back to ui entity */
  	this.assQty_=(calcBaseEnty.distQty)
  	this.remQty_=(calcBaseEnty.remQty)
  	this.quantityGap_=(this.assQty - this.wishQty)
  	
  	/* Call respective DCs to set the calculation values */
  	calcBaseEnty.distEntity.foreach(calcDcEnty => doAssignDCCalcValues(calcDcEnty,isFromAutoExport,calcBaseEnty.avg,isZeroMoq=isZeroMoq))	
  }//end of assign values 
    
  /**
   * To reset the values to DC after calculation 
   */
  def doAssignDCCalcValues(calcDCEnty: CalcDistributionEntity,isFromAutoExport:Boolean = false, avg: ArtVarGeb =null,isZeroMoq:Boolean =false):Unit = {
  	/* Set article info, back to ui entity */  	
    var reqDCOption = getDC(calcDCEnty.dcNr)
    var articleGlue:StockAssignmentArticleGlue = null
    if(isFromAutoExport) {
    articleGlue = new StockAssignmentArticleGlue()
    }
  	if(reqDCOption == None) return 
      var reqDC = reqDCOption.get
 
      /* Set dc info, back to ui entity */
      reqDC.assQty_=(calcDCEnty.distQty)
      reqDC.remQty_=(calcDCEnty.remQty)
  	reqDC.quantityGap_=(reqDC.assQty - reqDC.wishQty)		
  	
      /* To set the calculation required status */
  	reqDC.isCalcRequired_=(calcDCEnty.isCalcRequired)  	
		
      /* To set the store info from calc to store in respective dc */
      calcDCEnty.storeInfo.getOrElse(List()).foreach(calcSTEnty =>
				reqDC.stEntities.filter(_.hier_lfd == calcSTEnty.storeId).map(stEnty => {
          if(isZeroMoq){
          stEnty.akt_menge =getTwoDicimal1(calcSTEnty.akt_menge)
				  stEnty.assQty1_= (getTwoDicimal1(calcSTEnty.dist1))
          stEnty.assQty2_= (getTwoDicimal1(calcSTEnty.dist2))
          stEnty.assQty3_= (getTwoDicimal1(calcSTEnty.dist3))
					stEnty.assQty4_= (getTwoDicimal1(calcSTEnty.dist4))								
          stEnty.assQty_= (getTwoDicimal1(stEnty.assQty1 + stEnty.assQty2 + stEnty.assQty3 + stEnty.assQty4))
          stEnty.quantityGap_= (getTwoDicimal1(stEnty.assQty - stEnty.wishQty))}
          else{
          stEnty.akt_menge =calcSTEnty.akt_menge
          stEnty.assQty1_=(calcSTEnty.dist1)
          stEnty.assQty2_=(calcSTEnty.dist2)
          stEnty.assQty3_=(calcSTEnty.dist3)
          stEnty.assQty4_=(calcSTEnty.dist4)                
          stEnty.assQty_=(stEnty.assQty1 + stEnty.assQty2 + stEnty.assQty3 + stEnty.assQty4)
          stEnty.quantityGap_=(stEnty.assQty - stEnty.wishQty)
          }
        }))
		
      /* To set the order info from calc to respective order entity */
		calcDCEnty.ordInfo.getOrElse(List()).foreach(calcOrdEnty => 
			     reqDC.orderList.filter(_.ordNo == calcOrdEnty.orderNo).map(_.distQty = calcOrdEnty.assignedStock))	
		
	  /* To set the order info from calc to respective order entity */  		     
      for ((clcOrdId, calcSpEntyLi) <- calcDCEnty.ordStMap) {
        var hmOrdIdStLi = reqDC.ordStMap.filter(_._1 == clcOrdId)
        hmOrdIdStLi.nonEmpty match {
          case true => { /* Existing order id */
            var spEntyLi = hmOrdIdStLi.head._2
            var missingSpEntyLi = ListBuffer[SplitEntity]()
            calcSpEntyLi.foreach(calcSpEnty => {
              val reqSpEntyLi = spEntyLi.filter(_.storeId == calcSpEnty.storeId)
              reqSpEntyLi.isEmpty match {
                case true => { /* Not existing store, it is added by calc routine, Fix as part of IM20757505 */
                  val addedSplit = SplitEntity(calcSpEnty.storeId, calcSpEnty.dist1, calcSpEnty.dist2, calcSpEnty.dist3, calcSpEnty.dist4, this.tid, hmOrdIdStLi.head._1)
                  addedSplit.setChangeType(StateChangeType.ADD)
                  log.info("ADDED SPLIT ENTITY:" + addedSplit + " calcSpEnty storeId--" + calcSpEnty.storeId + "tid-- " + this.tid + "tidlief--" + hmOrdIdStLi.head._1)
                  
                if (isFromAutoExport) {
                  val isStoreDistEXistsAlready = articleGlue.checkStoreDistAlreadyExists(this.tid, hmOrdIdStLi.head._1, avg)
                  log.info("store id " + calcSpEnty.storeId + " tid " + this.tid + "tidlief" + hmOrdIdStLi.head._1+"isStoreDistEXistsAlready" +isStoreDistEXistsAlready)
                  if (!isStoreDistEXistsAlready) missingSpEntyLi.append(addedSplit)
                  else{
                  if (reqSpEntyLi.nonEmpty) {
                  val reqSpEnty = reqSpEntyLi.head  
                  if(isZeroMoq){
                  reqSpEnty.dist1 = getTwoDicimal1(calcSpEnty.dist1)
                  reqSpEnty.dist2 = getTwoDicimal1(calcSpEnty.dist2)
                  reqSpEnty.dist3 = getTwoDicimal1(calcSpEnty.dist3)
                  reqSpEnty.dist4 = getTwoDicimal1(calcSpEnty.dist4)
                  }else
                  {
                  reqSpEnty.dist1 = calcSpEnty.dist1
                  reqSpEnty.dist2 = calcSpEnty.dist2
                  reqSpEnty.dist3 = calcSpEnty.dist3
                  reqSpEnty.dist4 = calcSpEnty.dist4
                  }
                  }
                  }
                } else missingSpEntyLi.append(addedSplit)
                }
                case false => { /* Existing Store, assign calculated values */
                  if (reqSpEntyLi.size > 1) log.error(" Duplicate Store Exists in OrdID:" + clcOrdId + " STORE:" + calcSpEnty.storeId)
				  else{
                  if (reqSpEntyLi.nonEmpty) {
                  val reqSpEnty = reqSpEntyLi.head
                  if(isZeroMoq){
                  reqSpEnty.dist1 = getTwoDicimal1(calcSpEnty.dist1)
                  reqSpEnty.dist2 = getTwoDicimal1(calcSpEnty.dist2)
                  reqSpEnty.dist3 = getTwoDicimal1(calcSpEnty.dist3)
                  reqSpEnty.dist4 = getTwoDicimal1(calcSpEnty.dist4)
                  }else
                  {
                  reqSpEnty.dist1 = calcSpEnty.dist1
                  reqSpEnty.dist2 = calcSpEnty.dist2
                  reqSpEnty.dist3 = calcSpEnty.dist3
                  reqSpEnty.dist4 = calcSpEnty.dist4
                  }
                  }
				  }
                }
					}					
            })

            /* Set the SplitEnity which are added by calc routine to the respective map */
            if (missingSpEntyLi.nonEmpty) hmOrdIdStLi.head._2.appendAll(missingSpEntyLi)
          } //end of empty check.

          case false => { /* Not existing order, this can not be happen */ }
        } //end of map check of each order.
		}//end of ordSt map iteration.
    
  }//end of assign values   
  def getTwoDicimal1(value: Float) = {
    //(Math.floor(value * 10) / 10).toFloat;
       round(value*100).toFloat / 100
  }
  /**
	 * To get the required StockAssignDCEntity
	 */
	def getDC(dcNo: Int): Option[StockAssignDCEntity] = {
		var result: Option[StockAssignDCEntity] = None		
		val reqDC = dcEntities.filter(_.dcno == dcNo)
		if(reqDC.length > 0) result = Some(reqDC(0))		
		result
	}//end of getDC
	
	/**
	 * To get the CalcStoreEntity object based on the given StockAssignStoreEntity
	 */
	def getCalcStoreEnty(stEnty: StockAssignStoreEntity): CalcStoreEntity = {
		CalcStoreEntity(stEnty.hier_lfd, stEnty.fixed, stEnty.wishQty,   			
  					stEnty.wishQty1, stEnty.wishQty2, stEnty.wishQty3, stEnty.wishQty4, 
  					stEnty.assQty, stEnty.assQty1, stEnty.assQty2, stEnty.assQty3, stEnty.assQty4, 0, stEnty.dcNumber, akt_menge=stEnty.akt_menge,artDistPerct=stEnty.artDistPerct)
	}
	def isQuantityGapBalanced()={    
   quantityGap>=0&&dcEntities.forall(_.isQuantityGapBalanced)
  }
  
  def quantityGapForDisplay()={
    if(isQuantityGapBalanced){
      quantityGap
    }else{      
      dcEntities.filter(!_.isQuantityGapBalanced).foldLeft(0f)(_+_.quantityGapForDisplay)      
    }
  }
	
	
	/**
	 * To get the assigned quantity of a given store.
	 */
    def getStoreAssQty(sid:Int):Option[Float] = {
	  var result:Option[Float] = None
	  dcEntities.foreach(dc => {
	    val reqStli = dc.stEntities.filter(_.sid == sid)
	    reqStli.nonEmpty match {
	      case true  => result = Some(reqStli.head.assQty)  
	      case false => /* Do nothing */
	    }
	  })
	  result
	}
		
	/** To print the values, for testing */
	def printCalcEntity(cbe: CalcBaseEntity):Unit = {
		log.info("********************* CalcBaseEntity for ARTICLE:" + cbe.avg  + " ****************************")		
		log.info(" AVG:" + cbe.avg + "\t" + "\t" + cbe.wishQty + "\t" + cbe.distQty  + "\t" + cbe.remQty)				
		cbe.distEntity.foreach(dc => {						
			log.info("====================================================================================")
			log.info("  DC:" + dc.dcNr + "  INFO: " + dc.moq + "\t" + dc.moqFlag + "\t" + dc.wishQty + "\t" + dc.distQty  + "\t" + dc.remQty)
			dc.ordInfo.getOrElse(List()).foreach(ord =>  log.info("   ord: " +  ord.orderNo + "\t" + ord.deliveryDate +  "\t" + ord.orderedStock + "\t" + ord.physicalStock + "\t" + ord.assignedStock  + "\t" + ord.remStock))
			dc.storeInfo.getOrElse(List()).foreach(st =>  log.info("   st: " +  st.storeId + "\t" + st.wish + "\t" +st.split1 + "\t" +st.split2 + "\t" +st.split3 + "\t" +st.split4 + "\t" +" => "+ st.dist + "\t" + st.dist1 + "\t" + st.dist2 + "\t" + st.dist3 + "\t" + st.dist4))
			for ((clcOrdId, lbCalcSpEnty) <- dc.ordStMap) {								
				lbCalcSpEnty.foreach(split => log.info(   "   sp:" + clcOrdId  + "\t" + split.storeId + "\t" + split.dist1 + "\t" + split.dist2 + "\t" + split.dist3 + "\t" + split.dist4))				
			}//end of ordSt map iteration.
		  var dcAssQty = dc.ordStMap.foldLeft(0f)((a, b) => a + b._2.foldLeft(0f)((c, d) => c + (d.dist1 + d.dist2 + d.dist3 + d.dist4)))
		  log.info(" DC:" + dc.dcNr + " assQty:" +  dcAssQty + " isCalcRequired:" + dc.isCalcRequired) 
		})		
	}//end of print operation.
}//end of class