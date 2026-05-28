package net.metrosystems.ufm.ordermaintenance.xdock.entity

import java.lang.{Boolean => JBoolean}
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants.{STATUS_ADD, STATUS_EXP, STATUS_QU_UPD, STATUS_UPD, STATUS_PR_UPD, STATUS_EPR, STATUS_PRE_DEL, STATUS_DEL, STATUS_NEW, STATUS_ORDERED, STATUS_NOTIFIED,STATUS_ILAND, STATUS_PR_QU_UPD,STATUS_DAT_UPD,STATUS_WWS,STATUS_CLO}
import net.metrosystems.ufm.ordermaintenance.xdock.OMXDCalcRoutine
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.DateUtil
import org.apache.wicket.markup.html.WebMarkupContainer

/**
 * An entity which holds omsd article information.
 */
@serializable
case class OMXDArticleEntity (        var sgNr:Int 
								    , var art: Int
                                    , var variant: Int
									, var gebi: Int
									, var ufmOrdPrice:Float
									, var ordNo:Long
									, var dcMoq : 		Float	
			                        , var dcOrdFactor : JBoolean	
                                    , var suppMoq : 		Float	
			                        , var suppOrdFactor : JBoolean
			                        , var ordStatus: String     //zb_bestullung.bestell_status
									, var distOrdStatus: String //zb_bkz_vertililung.exprot_to_mdls 
									, var stocDelDay: 	Date     //ui will not show							
									, var stocOrdDay: 	Date     //ui will not show
									, var distDelDay:Date      
									, var distOrdDay:Date        //ui will not show  //zb_bestullung.bestell_dat for distribution
									, var suppNo:Int
									, var suppName:      String
									, var projArtId:Int
									, var tid:Long
									, var dbUfmOrdPrice:Float
									, var isSelected: Boolean = false) extends StateChange {	
  
  /* Prepare the avg object */
  def avg = new ArtVarGeb(art, variant, gebi) 
  var dcEntities: ListBuffer[OMXDDCEntity] = new ListBuffer()  
   var merchGrp:String =""
  var cbb           = 0
  var _pt           = ""
  var _artBlockingCode = ""
  var subSysNo      = 0
  var artDesc       = ""
  var promo       = ""
  var sortText      = ""
  var sizeText      = ""
  var mmsBubp       = 0f
  var projId        = 0l
  var distUpdStatus = ""
  var ordFlagWWS = 0
  var distFlagWWS = 0
   var artlevelSel:WebMarkupContainer =null
   var _IBCheck:Boolean=false
def getIBCheck = _IBCheck
  def setIBCheck_=(value: Boolean): Unit = {
    if(merchGrp!="")
     //setChangeType(StateChangeType.UPDATE)
    _IBCheck = value
  }
  
   var _selectedDC: Int = _
   def getSelectedDC = _selectedDC
   def setSelectedDC_=(value: Int): Unit = {
    _selectedDC = value
  }
   
   var _selOrdForAddArt: Long = _
   def getSelOrdForAddArt = _selOrdForAddArt
   def setSelOrdForAddArt_=(value: Long): Unit = {
     _selOrdForAddArt = value
   }
    
  var mrp:Float = 0
  var vat:Float = 0
  var EK_MWST:Int = 0
  var hsn:String = null
  var cGST:Float = 0
  var sGST:Float = 0
  var iGST:Float = 0
  var cess:Float = 0
  var orgUfmOrdPrice:Float= 0
    
  var oldStocDelDay: Date = null
  var orgDistDelDay: Date = null    
  var isConvertedToRSUH = false
var changedDate:Date  =new Date

  var ordQty  = 0f
  var stDistQty    = 0f
  
  var is1StAddArtcile = false 
  
  var isSplitAllowed = false   //if assortment is allowed to split, and this will be true, used for confirmation msg to create split order.
  var ordType   = ""      //After save, if an order is split, then this type is 'MLAND'/'ILAND' else ""   
  val isSplitOrder = () => ordType match { 
    case (RootAppConstants.STATUS_ILAND | RootAppConstants.STATUS_MLAND) => true 
    case _ => false 
  }
  val isILandOrd =  () =>  ordType match { 
    case RootAppConstants.STATUS_ILAND => true 
    case _ => false 
  }
  val isMLandOrd =  () => ordType match { 
    case RootAppConstants.STATUS_MLAND => true 
    case _ => false 
  }
  
  /** To get/set the required packing type */
  def pt = _pt
  def pt_=(value: String): Unit = {   
    _pt = value
  } 
  
 def artBlockingCode = _artBlockingCode
  def artBlockingCode_=(s: String): Unit = {
    _artBlockingCode = s
  }
  
  lazy val _stores  =  ListBuffer[OMXDStoreEntity]()  
  var dbOrdQty = 0f

  val ARTICLE = "ARTICLE"
  val STORE   = "STORE"
  
  def stores = _stores
  def stores_=(lb: ListBuffer[OMXDStoreEntity]): Unit = {  
    _stores.clear()
    _stores.appendAll(lb)
    
    this.dbOrdQty_=(stores.foldLeft(0f)(_+_.orgDistQty))
  }
  
  def divQty = if(stores.headOption != None) stores.head.divQty else 0f
  
  /**
   * To set the calculation field values, initially.
   */
  def evaluateCalcFields(): Unit = {
    ordQty_=(stores.foldLeft(0f)(_+_.distQty))
    stDistQty_=(stores.foldLeft(0f)(_+_.distQty) + divQty)
    /* Set the article distributed update status, by fetching store upd status */
    //getDistUpdStatus
    getDCDistUpdStatus
  }//end of evaluateCalcFields
  
  
   /**
   * To set the calculation field values, initially.
   */
  def evaluateCalcFieldsForRush(): Unit = {
    ordQty_=(dcEntities.flatMap(_.stEntities).foldLeft(0f)(_+_.distQty))
    stDistQty_=(dcEntities.flatMap(_.stEntities).foldLeft(0f)(_+_.distQty))
    /* Set the article distributed update status, by fetching store upd status */
    getDistUpdStatus
    
  }//end of evaluateCalcFields
  
  /**
   * To get the change type of an article.
   */
  override def getChangeType() = {
    if(this.isFreshDist() && this.isStoreQtyExists()) {
      this.resetChangeType; this.setChangeType(StateChangeType.ADD)
    } else if(this.isStoreUpdated()) {
      this.setChangeType(StateChangeType.UPDATE)
    }
    this.changeType
  }//end of getChangeType
  
  /**
   * To get the OMXDCalcBaseEntity for an article which will be used to send as a parameter for calc routine.
   */    
  def getCalcParamEntity(isPreferredSt:Boolean=false, isDistributionKey: Boolean = false): OMXDCalcBaseEntity = {  	
  	OMXDCalcBaseEntity(avg, ordQty, 0f, dcMoq, dcOrdFactor, suppMoq, suppOrdFactor, stores.filter(_.sid > 0),isPreferredSt=isPreferredSt, isDistributionKey=isDistributionKey)
  }
  
  def doAssignArticleCalcValues(calcBaseEnty: OMXDCalcBaseEntity) {
    /* Set article info, back to ui entity */
  	this.ordQty_=(calcBaseEnty.ordQty)
  	this.stores_=(calcBaseEnty.stLi)
     val res = calcBaseEnty.stLi.groupBy(_.hier_lfd)
    this.stores.foreach(eleSt => {
      if (res.contains(eleSt.hier_lfd)) {
        eleSt.setStoreShare_=(res.get(eleSt.hier_lfd).get.head.getStoreShare)
        eleSt.setStoreDistPercentage_=(res.get(eleSt.hier_lfd).get.head.getStoreDistPercentage)
      }
    })
  	evaluateCalcFields()
  }
  
  
  def doAssignArticleCalcValuesForRush(calcBaseEnty: OMXDCalcBaseEntity, dc: OMXDDCEntity) {
    /* Set article info, back to ui entity */
   // this.ordQty_=(calcBaseEnty.ordQty)
   
    
    
    val selectedDc =this.dcEntities.filter { ele => ele.dcno== dc.dcno}.head
    selectedDc.stEntities.clear()
    selectedDc.stEntities.appendAll(calcBaseEnty.stLi)
     val res = calcBaseEnty.stLi.groupBy(_.hier_lfd)
    selectedDc.stEntities.foreach(eleSt => {
      if (res.contains(eleSt.hier_lfd)) {
        eleSt.setStoreShare_=(res.get(eleSt.hier_lfd).get.head.getStoreShare)
        eleSt.setStoreDistPercentage_=(res.get(eleSt.hier_lfd).get.head.getStoreDistPercentage)
      }
    })
  //  selectedDc.assQty_=(selectedDc.stEntities.foldLeft(0f)(_ + _.distQty1))
   // evaluateCalcFields()
  }
  
  /**
   * To execute the calculation routine
   */
  def doRunCalcRoutine(level: String, calcRoutine: OMXDCalcRoutine, roundVal:Float = 0f,isPreferredSt:Boolean=false, isDistributionKey: Boolean = false): Option[OMXDCalcBaseEntity] = {
    var cbEnty: Option[OMXDCalcBaseEntity] = None
    level match {
      case ARTICLE => {
        var inputParam = getCalcParamEntity(isPreferredSt=isPreferredSt, isDistributionKey=isDistributionKey)
        OMXDCalcRoutine.printStores(this.stores, "BEFORE ART CALC")
        doAssignArticleCalcValues(calcRoutine.doCalcForArticle(inputParam))        
     	OMXDCalcRoutine.printStores(this.stores, "AFTER ART CALC")
      }

      case STORE => {
        var inputParam = getCalcParamEntity(); inputParam.roundedValue_=(roundVal)
        OMXDCalcRoutine.printStores(this.stores, "BEFORE ST CALC")
        doAssignArticleCalcValues(calcRoutine.doCalcForStore(inputParam))        
     	OMXDCalcRoutine.printStores(this.stores, "AFTER ST CALC")
      }
      case _ => /* Nothing to do */
    } //end of level check.

    cbEnty
  } //end of doRunCalcRoutine
  
  
  
  
  /**
   * To execute the calculation routine
   */
  def doRunCalcRoutineForRush(level: String, calcRoutine: OMXDCalcRoutine,  dc: OMXDDCEntity,roundVal:Float = 0f,isPreferredSt:Boolean=false, isDistributionKey: Boolean = false, isBBXD: Boolean = false): Option[OMXDCalcBaseEntity] = {
    var cbEnty: Option[OMXDCalcBaseEntity] = None
    level match {
      case ARTICLE => {
        var inputParam = OMXDCalcBaseEntity(avg, dc.assQty, 0f, dc.moq, dc.orderFactor, suppMoq, suppOrdFactor, dc.stEntities.filter(_.sid > 0),isPreferredSt=isPreferredSt, isDistributionKey=isDistributionKey)
        OMXDCalcRoutine.printStores(dc.stEntities, "BEFORE ART CALC")
        doAssignArticleCalcValuesForRush(calcRoutine.doCalcForArticle(inputParam, isBBXD),dc)        
      OMXDCalcRoutine.printStores(dc.stEntities, "AFTER ART CALC")
      }
       case STORE => {
         var inputParam = OMXDCalcBaseEntity(avg, dc.assQty, 0f, dc.moq, dc.orderFactor, suppMoq, suppOrdFactor, dc.stEntities.filter(_.sid > 0),isPreferredSt=isPreferredSt, isDistributionKey=isDistributionKey)
         inputParam.roundedValue_=(roundVal)
        OMXDCalcRoutine.printStores(this.stores, "BEFORE ST CALC")
        doAssignArticleCalcValuesForRush(calcRoutine.doCalcForStore(inputParam),dc)        
      OMXDCalcRoutine.printStores(this.stores, "AFTER ST CALC")
      }
      case _ => /* Nothing to do */
    } //end of level check.

    cbEnty
  } //end of doRunCalcRoutineForRush

  /**
   * This will be used when an article is refreshed in store view and not exists in DB.
   */
  def clearStoreQty():Unit = { stores.filter(_.distQty > 0).foreach(st => {st.distQty_=(0f); st.setChangeType(StateChangeType.UPDATE)}) } 
  
   /**
   * This will be used when entered quantity is zero.
   */
  def clearStoreQtyForRush():Unit = { dcEntities.foreach(ele => {
    ele.stEntities.filter(_.distQty > 0).foreach(st => {st.distQty_=(0f); st.setChangeType(StateChangeType.UPDATE)}) 
    ele.assQty =ele.stEntities.foldLeft(0f)(_+_.distQty)
  }) }
  
  /**
   * To know whether any child/Store is updated or not.
   * @return true - if updated, false otherwise.
   */
  def isStoreUpdated() : Boolean = (stores.view.filter(_.changeType == StateChangeType.UPDATE).size > 0)
  
  def isILandStModified() : Boolean = {
    val stGrIds = stores.map(st => if(st.isIslandSt && st.tid > 0) st.stGrId else -9)
    (stores.view.filter(st => 
      (st.isIslandSt  && st.distQty > 0f && !stGrIds.contains(st.stGrId)  && (st.changeType == StateChangeType.ADD || st.changeType == StateChangeType.UPDATE) )
    ).size > 0)
  }
  def isMLandStModified() : Boolean = (stores.view.filter(ele => (!ele.isIslandSt && ele.distQty > 0f && (ele.changeType == StateChangeType.ADD || ele.changeType == StateChangeType.UPDATE))).size > 0)
  
  /** To know whether any store is having qty. */
  def isStoreQtyExists(): Boolean = (stores.view.filter(st => st.distQty > 0f).size > 0)
  
  /** To know whether the article is updated by changing any of its childs (Stores) */
  def isArtleUpdated() = (this.changeType == StateChangeType.UPDATE ||  isStoreUpdated)
  
  /** To know whether, this art is fresh distribution or not -- If art status (distOrdStatus) is empty then it is fresh dist. */
  def isFreshDist():Boolean = (stores.view.filter(_.tid != -1l).size == 0 && divQty == 0f)
  
  def isAddedArticle: Boolean = stores.view.filter(st=>(st.distUpdStatus.equalsIgnoreCase(STATUS_ADD) && st.distFlagWWS==0)).size > 0
  
  val tidProjArtId =  ("\'"+ this.tid + ":" + this.projArtId + "\'")
  
  def getDCDistUpdStatus(): Unit = {
    dcEntities.foreach(eleDC => {
      var result = (eleDC.stEntities.filter(_.distUpdStatus.trim.nonEmpty).headOption match {
        case Some(x) => x.distUpdStatus
        case _       => ""
      })

      result = (result match {
        case STATUS_NEW => {
          val stUpdStatusLi = eleDC.stEntities.map(_.distUpdStatus)
          if (stUpdStatusLi.contains(STATUS_PR_UPD)) STATUS_PR_UPD
          else if (stUpdStatusLi.contains(STATUS_QU_UPD)) STATUS_QU_UPD
          else if (stUpdStatusLi.contains(STATUS_UPD)) STATUS_UPD
          else if (stUpdStatusLi.contains(STATUS_EXP)) STATUS_EXP
          else if (stUpdStatusLi.contains(STATUS_PR_QU_UPD)) STATUS_PR_QU_UPD
          else result
        }
        case _ => result

      })
      val stUpdStatusLi = eleDC.stEntities.map(_.distUpdStatus)
      result match {
        case STATUS_EXP => {
          if (stUpdStatusLi.contains(STATUS_QU_UPD)) eleDC.setUpdStatus_=(STATUS_QU_UPD)
          else if (stUpdStatusLi.contains(STATUS_UPD)) eleDC.setUpdStatus_=(STATUS_UPD)
          else if (stUpdStatusLi.contains(STATUS_PR_UPD)) eleDC.setUpdStatus_=(STATUS_PR_UPD)
          else if (stUpdStatusLi.contains(STATUS_PR_QU_UPD)) eleDC.setUpdStatus_=(STATUS_PR_QU_UPD)
          else eleDC.setUpdStatus_=(result)
           val flag = eleDC.stEntities.filter(_.distUpdStatus==eleDC.getUpdStatus).sortBy ( x => x.distFlagWWS ).map ( _.distFlagWWS ).headOption match {
                      case Some(x)=>x
                      case _=>0
                    }
            if (flag > 1 && eleDC.getUpdStatus == STATUS_PRE_DEL) eleDC.setUpdStatus_=(STATUS_DEL)
            else if (flag > 1 && eleDC.getUpdStatus != STATUS_DEL && eleDC.getUpdStatus != STATUS_CLO) eleDC.setUpdStatus_=(STATUS_EXP)
            else if (flag ==1) eleDC.setUpdStatus_=(STATUS_WWS)
            else eleDC.setUpdStatus_=(eleDC.getUpdStatus)
        }
        case _ => { val flag = eleDC.stEntities.filter(_.distUpdStatus==result).sortBy ( x => x.distFlagWWS ).map ( _.distFlagWWS ).headOption match {
                      case Some(x)=>x
                      case _=>0
                    }
            if (flag > 1 && result == STATUS_PRE_DEL) eleDC.setUpdStatus_=(STATUS_DEL)
            else if (flag > 1 && result != STATUS_DEL && result != STATUS_CLO) eleDC.setUpdStatus_=(STATUS_EXP)
            else if (flag ==1) eleDC.setUpdStatus_=(STATUS_WWS)
            else eleDC.setUpdStatus_=(result) 
        }
      }
    })
  }
  
  def getDistUpdStatus:String = {
    var result = (stores.filter(_.distUpdStatus.trim.nonEmpty).headOption match {
      case Some(x) => x.distUpdStatus
      case _ => "" })
      
    result = (result match {
      case STATUS_NEW => {
        val stUpdStatusLi = stores.map(_.distUpdStatus)
        if(stUpdStatusLi.contains(STATUS_PR_UPD))  STATUS_PR_UPD
        else if(stUpdStatusLi.contains(STATUS_QU_UPD)) STATUS_QU_UPD
        else if(stUpdStatusLi.contains(STATUS_UPD)) STATUS_UPD
        else if(stUpdStatusLi.contains(STATUS_EXP)) STATUS_EXP 
        else if(stUpdStatusLi.contains(STATUS_PR_QU_UPD)) STATUS_PR_QU_UPD
        else result        
      }
      case _  => result 
    })  
      
    /* If store is having both EXP and UPD status then we need to set UPD to the article as updsatus*/  
    val stUpdStatusLi = stores.map(_.distUpdStatus)
    result match {
      case STATUS_EXP => {
         if(stUpdStatusLi.contains(STATUS_QU_UPD)) distUpdStatus_=(STATUS_QU_UPD)
         else if(stUpdStatusLi.contains(STATUS_UPD)) distUpdStatus_=(STATUS_UPD)
         else if(stUpdStatusLi.contains(STATUS_PR_UPD)) distUpdStatus_=(STATUS_PR_UPD)
         else if(stUpdStatusLi.contains(STATUS_PR_QU_UPD)) distUpdStatus_=(STATUS_PR_QU_UPD)
         else distUpdStatus_=(result)
         
         val flag = stores.filter(x=>x.distUpdStatus==distUpdStatus && x.distFlagWWS==1).map ( _.distFlagWWS ).headOption match {
                      case Some(x)=>x
                      case _=>0
                    }
                if(flag>1 && distUpdStatus==STATUS_PRE_DEL) distUpdStatus_=(STATUS_DEL)              
                else if(flag>1 && distUpdStatus!=STATUS_DEL && distUpdStatus!=STATUS_CLO) distUpdStatus_=(STATUS_EXP)
                else if(flag==1)  distUpdStatus_=(STATUS_WWS)
                else distUpdStatus_=(distUpdStatus)
                
      }
      case _ => { val flag = stores.filter(x=>x.distUpdStatus==result && x.distFlagWWS==1).map ( _.distFlagWWS ).headOption match {
                      case Some(x)=>x
                      case _=>0
                    }
                if(flag>1 && result==STATUS_PRE_DEL) distUpdStatus_=(STATUS_DEL)              
                else if(flag>1 && result!=STATUS_DEL && result!=STATUS_CLO) distUpdStatus_=(STATUS_EXP)
                else if(flag==1)  distUpdStatus_=(STATUS_WWS)
                else distUpdStatus_=(result)
      }
    }  
    
    /**
     * If re-added the deleted article, the 'distUpdStatus' is set to 'ADD'  
     
    (this.changeType == StateChangeType.ADD) match {
      case true => {
        result match {
          case STATUS_DEL => distUpdStatus_=(STATUS_ADD)
          case _ => /* Nothing to do */
        }
      }
      case _ => /* Nothing to do */
    }    */
    distUpdStatus
  } 
  
  def isPriceChanged = () => (ufmOrdPrice != dbUfmOrdPrice)
  def isQtyChanged = () => _stores.filter(_.changeType == StateChangeType.UPDATE).headOption != None
  def isQtyChanged_TEST = () => (ordQty != dbOrdQty)
  
  /* To check for supplier communication.*/
  val lbStatus:ListBuffer[String] = new ListBuffer().+=(STATUS_ADD, STATUS_PRE_DEL, STATUS_QU_UPD, STATUS_UPD,STATUS_PR_UPD)
  val isExportReq = () =>  {(((ordQty + dbOrdQty) > 0f && getChangeType() == StateChangeType.ADD) || getChangeType() == StateChangeType.DELETE 
        		|| getChangeType() == StateChangeType.UPDATE || lbStatus.contains(getDistUpdStatus))}
  
  def getStoreOrdQty = stores.foldLeft(0f)(_+_.distQty) 
  def getStoreOrdQty(excludedSt: Int) = stores.filter(_.sid != excludedSt).foldLeft(0f)(_+_.distQty) 
  def getRoundParams(ordQtyParam:Float = this.ordQty) = OMXDRoundParamEntity(ordQtyParam, dcMoq, dcOrdFactor, suppMoq, suppOrdFactor)
  
  def isAddEprStatus = (distUpdStatus.equals(STATUS_ADD) && distOrdStatus.equals(STATUS_EPR))

  def isDCLevelSelectable = () => {
    this.dcEntities.filter(_.distOrdStatus.nonEmpty).size > 0 &&
      this.dcEntities.filter(_.distOrdStatus.nonEmpty).map(_.distOrdStatus).contains(STATUS_EXP) &&
      !this.dcEntities.filter(_.getUpdStatus.nonEmpty).map(_.getUpdStatus).contains(STATUS_PRE_DEL)&&
      //!this.dcEntities.filter(_.getUpdStatus.nonEmpty).map(_.getUpdStatus).contains(STATUS_DEL) &&
      this.changeType != StateChangeType.DELETE
  }
  
  /** When user select the 'Select All' check box, this will decide whether that article is able to select or not  */
  def isSelectable = () => {(
     !this.distOrdStatus.isEmpty                && 
	 !this.distOrdStatus.equals(STATUS_NEW)     &&    /* Note this */
	 !this.distOrdStatus.equals(STATUS_EPR)     && 
	  this.changeType != StateChangeType.DELETE && 
	 !this.distUpdStatus.equals(STATUS_PRE_DEL) && 
	 !this.distUpdStatus.equals(STATUS_DEL)
  )}
  
  /**
   * To know whether the QTY and PRICE can be editable.
   */
  def isEditable = (isBBXDType:Boolean) => {(
	  this.changeType != StateChangeType.DELETE && 
	 !this.distUpdStatus.equals(STATUS_PRE_DEL) && 
	 !this.distUpdStatus.equals(STATUS_DEL)	 &&
	 
     //!this.distOrdStatus.equals(STATUS_EPR) 	&&
	 ((this.distUpdStatus.equals(STATUS_ADD) && this.distOrdStatus.equals(STATUS_EPR)) || (this.ordStatus.equals(STATUS_DAT_UPD) && this.distOrdStatus.equals(STATUS_EPR)) || !this.distOrdStatus.equals(STATUS_EPR)) &&
     
	 !(isBBXDType && this.ordStatus.equals(STATUS_NOTIFIED))	&&
	 !(isBBXDType && this.ordStatus.equals(STATUS_ORDERED)) && 
	 !(isBBXDType && this.ordStatus.equals(STATUS_NEW))
  )}
  
  /** To clear the existing statuses, this will be used when article is re-added in BBXD process. */
  def clearStatusForAddArt = {
    this.ordStatus_=(""); this.distOrdStatus_=(""); this.stores.foreach(_.distUpdStatus_=(""))
    this.getDistUpdStatus
  } 
  
  def isOnlyPriceUpdated:Boolean  = ((distUpdStatus.trim().equalsIgnoreCase("") || distUpdStatus.equalsIgnoreCase(STATUS_ADD) || distUpdStatus.equalsIgnoreCase(STATUS_NEW) || distUpdStatus.equalsIgnoreCase(STATUS_EXP) || distUpdStatus.equalsIgnoreCase(STATUS_PR_UPD))&& isPriceChanged() && !isQtyChanged())
  def isOnlyOrdQtyUpdated:Boolean = ((distUpdStatus.trim().equalsIgnoreCase("") || distUpdStatus.equalsIgnoreCase(STATUS_ADD) || distUpdStatus.equalsIgnoreCase(STATUS_NEW) || distUpdStatus.equalsIgnoreCase(STATUS_EXP) || distUpdStatus.equalsIgnoreCase(STATUS_QU_UPD)  || distUpdStatus.equalsIgnoreCase(STATUS_UPD) ) && isQtyChanged() && !isPriceChanged())
  def isPrQtyUpdated:Boolean      = (((distUpdStatus.trim().equalsIgnoreCase("")|| distUpdStatus.equalsIgnoreCase(STATUS_ADD) || distUpdStatus.equalsIgnoreCase(STATUS_NEW) || distUpdStatus.equalsIgnoreCase(STATUS_EXP)) && isPriceChanged() && isQtyChanged()) || 
		  							 (distUpdStatus.equalsIgnoreCase(STATUS_PR_UPD) && isQtyChanged()) ||
		  							 (distUpdStatus.equalsIgnoreCase(STATUS_QU_UPD) && isPriceChanged())  ||
		  							 (distUpdStatus.equalsIgnoreCase(STATUS_UPD)    && isPriceChanged())  || 
		  							 (distUpdStatus.equalsIgnoreCase(STATUS_PR_QU_UPD) )    ) 
		  							 
 def isDelDayChanged = (distDelDay != null && orgDistDelDay != null &&  !DateUtil.isSameDay(distDelDay, orgDistDelDay))		  							 
}//end of OMXDArticleEntity