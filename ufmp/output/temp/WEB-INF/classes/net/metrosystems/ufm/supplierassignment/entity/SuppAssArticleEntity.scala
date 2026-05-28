package net.metrosystems.ufm.supplierassignment.entity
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
import net.metrosystems.ufm.common.calc.CalcOrderEntity
import net.metrosystems.ufm.common.calc.CalcStoreBaseEntity
import scala.collection.immutable.HashMap
import net.metrosystems.base.util.UFMLogger.log
import java.util.Date


@serializable
case class SuppAssArticleEntity (var projArtId: Int
            , var _sortgroup: Int
			, var _artNo: Int
			, var _varNo: Int
			, var _varDesc : String
			, var _bundleNo : Int
			, var _subSysNo: Int
			, var _articleDesc : String
			, var _sortText: String
			, var _sizeText: String
			, var _cbb : Int			
			, var _wishQty : Float 
			, var _assQty  : Float
			, var _qtyGap  : Float
			, var _remQty  : Float
			, var _pushQty : Float
			, var tid: Int = -1
			, var dcEntities: ListBuffer[SuppAssDCEntity] = new ListBuffer()			
			) extends Persistable[SuppAssArticleEntity] with StateChange { 
  
	val ARTICLE = "ARTICLE"
	val DC      = "DC"
	val STORE   = "STORE"
		
	private var _isSelected = false
	def avg = new ArtVarGeb(artNo, varNo, bundleNo)
	
  val tablename ="ZB_BESTELLUNG_BKZ"
  private var _exAllocate    = 0f
  private var _tmpExAllocate = 0f
  
 
    
    
    def exAllocate =  _exAllocate
	def exAllocate_=(f: Float): Unit = {		
		_exAllocate = f
	}
    
    
	def tmpExAllocate =  _tmpExAllocate
	def tmpExAllocate_=(f: Float): Unit = {		
		_tmpExAllocate = f
	}   

    
  	
	def sortgroup = _sortgroup
	def sortgroup_=(i: Int): Unit = {		
		_sortgroup = i
	}

	
    def artNo =  _artNo
    def artno_=(i: Int): Unit = {       
        _artNo = i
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
	
	def qtyGap =  _qtyGap
	def qtyGap_=(f: Float): Unit = {		
		_qtyGap = f
	}
	
	def remQty =  _remQty
	def remQty_=(f: Float): Unit = {		
		_remQty = f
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
				
		if(dcEntities.filter(_._qtyGap < 0).size > 0) {
			/* Negetive qty gaps are there, so we need to sumup only negetive values and show it in article with red traffic light */
			_qtyGap = dcEntities.filter(_._qtyGap < 0).foldLeft(0f)(_+_._qtyGap)			
		} else {
			/* All are positive qty gaps, so sumup all positive values and show it in article with green traffic light */
			_qtyGap = dcEntities.foldLeft(0f)(_+_._qtyGap)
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
  def getCalcParamEntity(isForStore:Boolean = false): CalcBaseEntity = {  	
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
  				                                       Some(lbCaclOrderEnty.toList), Some(lbCalcStEnty.toList), hmCalcOrdStMap, dcEnty.isCalcRequired)
  		  		
  		/* Prepare the list of DCs, Next */
  		lbCalcDistEnty.append(cdEnty)
  	})
  	CalcBaseEntity(avg, new Date(), wishQty, assQty, remQty, lbCalcDistEnty.toList)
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
  		  		  		
  		lbCalcDistEnty.append(CalcDistributionEntity(0, dcEnty.dcno, dcEnty.moq, dcEnty.orderFactor, dcEnty.wishQty, dcEnty.assQty, dcEnty.remQty, 
  				                                       Some(lbCaclOrderEnty.toList), Some(lbCalcStEnty.toList), hmCalcOrdStMap))
  	})
  	
  	CalcBaseEntity(avg, new Date(), wishQty, assQty, remQty, lbCalcDistEnty.toList)  	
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
  def doRunCalcRoutine(level: String, calcRoutine: CalcRoutine, dcNo: Int = -1): Option[CalcBaseEntity] = {
  	var cbEnty: Option[CalcBaseEntity] = None
  	level match {
		  case ARTICLE => {		  	
		  	var inputParam = getCalcParamEntity()
		  	log.info(level + " : " + dcNo)		  	
		  	log.info(" INPUT:")
		  	printCalcEntity(inputParam)
		    cbEnty = Some(calcRoutine.doCalcForArticle(inputParam))				  	
		  	log.info(" CALCULATED ENTY: ")		
		  	printCalcEntity(cbEnty.get)
		  	doAssignArticleCalcValues(cbEnty.get)   
		  }
		  case DC => {
		  	var inputParam = getDCCalcParamEntity(dcNo)
		  	log.info(level + " : " + dcNo)		  	
		  	log.info(" INPUT:")
		  	printCalcEntity(inputParam)
		  	cbEnty = Some(calcRoutine.doCalcForDC(inputParam))  	
		  	log.info(" CALCULATED ENTY: ")		
		  	printCalcEntity(cbEnty.get)		  	
		  	doAssignArticleCalcValues(cbEnty.get) 			  	
		  }
		  case STORE =>	{
		  	var inputParam = getCalcParamEntity(false) //changed on 31st july for calc routine
		  	log.info(level + " : " + dcNo)		  	
		  	log.info(" INPUT:")
		  	printCalcEntity(inputParam)
		  	cbEnty =  Some(calcRoutine.doCalcForStore(inputParam))		  	
		  	
		  	/* If rem.stock of article is positive and rem.stock of each DC is positive then only it assign the values 
		  	 * to the original entity after calculation */
		  	if(cbEnty.get.remQty >= 0f && cbEnty.get.distEntity.filter(_.remQty < 0).size <= 0) {		  	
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
  def doAssignArticleCalcValues(calcBaseEnty: CalcBaseEntity):Unit = {
  	/* Set article info, back to ui entity */
  	this.assQty_=(calcBaseEnty.distQty)
  	this.remQty_=(calcBaseEnty.remQty)
  	this.qtyGap_=(this.assQty - this.wishQty)
  	
  	/* Call respective DCs to set the calculation values */
  	calcBaseEnty.distEntity.foreach(calcDcEnty => doAssignDCCalcValues(calcDcEnty))	
  }//end of assign values 
    
  /**
   * To reset the values to DC after calculation 
   */
  def doAssignDCCalcValues(calcDCEnty: CalcDistributionEntity):Unit = {
  	/* Set article info, back to ui entity */  	
  	var reqDCOption = getDC(calcDCEnty.dcNr)
  	if(reqDCOption == None) return 
  	var reqDC = reqDCOption.get
 
		/* Set dc info, back to ui entity */
		reqDC.assQty_=(calcDCEnty.distQty)
		reqDC.remQty_=(calcDCEnty.remQty)
  	reqDC.qtyGap_=(reqDC.assQty - reqDC.wishQty)		
  	
  	/* To set the calculation required status */
  	reqDC.isCalcRequired_=(calcDCEnty.isCalcRequired)  	
		
		/* To set the store info from calc to store in respective dc */
		calcDCEnty.storeInfo.getOrElse(List()).foreach(calcSTEnty =>
				reqDC.stEntities.filter(_.hier_lfd == calcSTEnty.storeId).map(stEnty => {										
					stEnty.assQty1_=(calcSTEnty.dist1)
					stEnty.assQty2_=(calcSTEnty.dist2)
					stEnty.assQty3_=(calcSTEnty.dist3)
					stEnty.assQty4_=(calcSTEnty.dist4)								
					stEnty.assQty_=(stEnty.assQty1 + stEnty.assQty2 + stEnty.assQty3 + stEnty.assQty4)
					stEnty.qtyGap_=(stEnty.assQty - stEnty.wishQty)
				})
			)
		
		/* To set the order info from calc to respective order entity */
		calcDCEnty.ordInfo.getOrElse(List()).foreach(calcOrdEnty => 
			     reqDC.orderList.filter(_.ordNo == calcOrdEnty.orderNo).map(_.distQty = calcOrdEnty.assignedStock))	
		
	  /* To set the order info from calc to respective order entity */  		     
		for ((clcOrdId, lbCalcSpEnty) <- calcDCEnty.ordStMap) {
			reqDC.ordStMap.filter(_._1 == clcOrdId).map(reqOrderEnty => {
				reqOrderEnty._2.foreach( spEnty => {
					var liCalcSpEnty = lbCalcSpEnty.filter(_.storeId == spEnty.storeId)
					if(liCalcSpEnty.size > 0) {
						var calcSpEnty = liCalcSpEnty(0)
						spEnty.dist1 = calcSpEnty.dist1
						spEnty.dist2 = calcSpEnty.dist2
						spEnty.dist3 = calcSpEnty.dist3
						spEnty.dist4 = calcSpEnty.dist4						
					}					
				})
			})
		}//end of ordSt map iteration.	     			     			    
  }//end of assign values   
  
  /**
	 * To get the required StockAssignDCEntity
	 */
	def getDC(dcNo: Int): Option[SuppAssDCEntity] = {
		var result: Option[SuppAssDCEntity] = None		
		val reqDC = dcEntities.filter(_.dcno == dcNo)
		if(reqDC.length > 0) result = Some(reqDC(0))		
		result
	}//end of getDC
	
	/**
	 * To get the CalcStoreEntity object based on the given StockAssignStoreEntity
	 */
	def getCalcStoreEnty(stEnty: SuppAssStoreEntity): CalcStoreEntity = {
		CalcStoreEntity(stEnty.hier_lfd, stEnty.fixed, stEnty.wishQty,   			
  					stEnty.wishQty1, stEnty.wishQty2, stEnty.wishQty3, stEnty.wishQty4, 
  					stEnty.assQty, stEnty.assQty1, stEnty.assQty2, stEnty.assQty3, stEnty.assQty4, 0, stEnty.dcNumber)
	}	
		
	/** To print the values, for testing */
	def printCalcEntity(cbe: CalcBaseEntity):Unit = {
		log.info("********************* CalcBaseEntity for ARTICLE:" + cbe.avg  + " ****************************")		
		log.info(" AVG:" + cbe.avg + "\t" + "\t" + cbe.wishQty + "\t" + cbe.distQty  + "\t" + cbe.remQty)				
		cbe.distEntity.foreach(dc => {						
			log.info("====================================================================================")
			log.info("  DC:" + dc.dcNr + "  INFO: " + dc.moq + "\t" + dc.moqFlag + "\t" + dc.wishQty + "\t" + dc.distQty  + "\t" + dc.remQty)
			dc.ordInfo.getOrElse(List()).foreach(ord =>  log.info("   ord: " +  ord.orderNo + "\t" + ord.deliveryDate + "\t" + ord.physicalStock + "\t" + ord.orderedStock + "\t" + ord.assignedStock  + "\t" + ord.remStock))
			dc.storeInfo.getOrElse(List()).foreach(st =>  log.info("   st: " +  st.storeId + "\t" + st.dist + "\t" + st.dist1 + "\t" + st.dist2 + "\t" + st.dist3 + "\t" + st.dist4))
			for ((clcOrdId, lbCalcSpEnty) <- dc.ordStMap) {								
				lbCalcSpEnty.foreach(split => log.info(   "   sp:" + clcOrdId  + "\t" + split.storeId + "\t" + split.dist1 + "\t" + split.dist2 + "\t" + split.dist3 + "\t" + split.dist4))				
			}//end of ordSt map iteration.
		  var dcAssQty = dc.ordStMap.foldLeft(0f)((a, b) => a + b._2.foldLeft(0f)((c, d) => c + (d.dist1 + d.dist2 + d.dist3 + d.dist4)))
		  log.info(" DC:" + dc.dcNr + " assQty:" +  dcAssQty + " isCalcRequired:" + dc.isCalcRequired) 
		})		
	}//end of print operation.
}//end of class