package net.metrosystems.ufm.ordermaintenance.stocdist.entity

import java.lang.{Boolean => JBoolean}
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants.{STATUS_ADD, STATUS_EXP, STATUS_UPD, STATUS_EPR, STATUS_PRE_DEL, STATUS_DEL,STATUS_DAT_UPD,ONLY_ART,ART_ORD}
import net.metrosystems.ufm.ordermaintenance.stocdist.OMSDCalcRoutine
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log

/**
 * An entity which holds omsd article information.
 */
@serializable
case class OMSDArticleEntity (        var sgNr:Int 
								    , var art: Int
                                    , var variant: Int
									, var gebi: Int
									, var ufmOrdPrice:Float
									, var ordNo:Long
									, var moq : 		Float	
			                        , var ordFactor : JBoolean									
									, var distOrdStatus: String
									, var stocOrdDay: Date
									, var stocDelDay: Date
									, var distDelDay:Date
									, var distOrdDay:Date
									, var suppNo:Int
									, var suppName:      String
									, var phyQty: Option[Float]
									, var ordQty: Float
									, var distQty: Float
									, var projArtId:Int
									, var tid:Long
									, var expNr:Int
									, var isSelected: Boolean = false) extends StateChange {
  /* Prepare the avg object */
  def avg = new ArtVarGeb(art, variant, gebi) 
   var merchGrp:String=""
   var kgPiece : Int      = 0
  var cbb           = 0
  var subSysNo      = 0
  var artDesc       = ""
  var promo       = ""
  var sortText       = ""
  var sizeText       = ""
  var mmsBubp:BigDecimal = 0
  var availQty  = 0f
  var projId    = 0l
  var projVLId    = 0l
  var distUpdStatus = ""
  var maxAllowedQty : Option[Float] = None
  var _packingType = "" 
 	var currDistQty  = 0f
  var _currDistQtytemp  = 0f
  var stDistQty    = 0f

  
  var is1StAddArtcile = false 
  var artBlockingCode =""
  var _remQty = 0f
  var artSelect = ""
  var tabIndex = 0
   
   var _IBCheck:Boolean=false
def getIBCheck = _IBCheck
  def setIBCheck_=(value: Boolean): Unit = {
    if(merchGrp!="")
     setChangeType(StateChangeType.UPDATE)
    _IBCheck = value
  }
  
 // var oldDistDelDay: Date = null
//  var orgDistDelDay: Date = null
  
  
  lazy val _stores  =  ListBuffer[OMSDStoreEntity]()  
  var dbCurrDistQty = 0f

  val ARTICLE = "ARTICLE"
  val STORE   = "STORE"
  
  var oldDistDelDay: Date = null
  var orgDistDelDay: Date = null
  var distBestellTyp: String = null
  var artStatus: String = ""
   private var _reqPerc = 0f
    
    def reqPerc =  _reqPerc
  def reqPerc__=(f: Float): Unit = {   
    _reqPerc = f
  }  
      /** To get/set the required packing type */
  def packingType = _packingType
  def packingType_=(value: String): Unit = {   
    _packingType = value
  }  
  
  /** To get/set the KGPIECE value  */
  def getKgPiece = kgPiece
  def setKgPiece_= (value: Int): Unit = {   
    kgPiece = value
  }
  
  /** To get/set the required currDistQtytemp  */
  def currDistQtytemp = _currDistQtytemp
  def currDistQtytemp_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _currDistQtytemp = f
  }
  
  def stores = _stores
  def stores_=(lb: ListBuffer[OMSDStoreEntity]): Unit = {  
    _stores.clear()
    _stores.appendAll(lb)
    
    this.dbCurrDistQty_=(stores.foldLeft(0f)(_+_.orgDistQty))
  }
  
  def divQty = if(stores.headOption != None) stores.head.divQty else 0f
  
  /**
   * To set the calculation field values, initially.
   */
  def evaluateCalcFields(): Unit = {
    currDistQty_=(stores.foldLeft(0f)(_+_.distQty))
    stDistQty_=(stores.foldLeft(0f)(_+_.distQty) + divQty)
    /* Set the article distributed update status, by fetching store upd status */
    getDistUpdStatus
  }//end of evaluateCalcFields
  
  /* To get rem stock of an article */
  def remQty: Float = {
    log.debug("distQty:" + distQty +  " currDistQty:" + currDistQty + " stDistQty:" + stDistQty +  " dbCurrDistQty" + dbCurrDistQty)
    stDistQty_=(stores.foldLeft(0f)(_+_.distQty) + divQty)
    var remQty = 0f
    artSelect == ONLY_ART || artSelect== ART_ORD  match {
      case true => {
        phyQty match {
      case Some(x) => remQty = (phyQty.get - distQty)
      case _       => remQty = (ordQty     - distQty)
    } //end of null check
      }
      case false => {
        phyQty match {
      case Some(x) => remQty = (phyQty.get - (distQty + (stDistQty - dbCurrDistQty)))
      case _       => remQty = (ordQty     - (distQty + (stDistQty - dbCurrDistQty)))
    } //end of null check
      }
    }
    

    log.debug(" remQty:Reulst:" + remQty)
    
    remQty
  }
  
  def checkRemQty()={
    stDistQty_=(stores.foldLeft(0f)(_+_.distQty) + divQty)
    var actualDistQty = distQty - currDistQty
    log.debug("distqtycheck:" + actualDistQty)
    var remQty = 0f
     phyQty match {
      case Some(x) => remQty = (phyQty.get - (actualDistQty + stDistQty))
      case _       => remQty = (ordQty     - (actualDistQty + stDistQty))
    } //end of null check
    log.debug("checkRemQty:Reulst:" + remQty)
    remQty
  }
  
  def remQty_=(f:Float)={
    _remQty = f
  }
  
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
   * To get the OMSDCalcBaseEntity for an article which will be used to send as a parameter for calc routine.
   */    

  def getCalcParamEntity(reqPerc:Float=0f,isPreferredSt:Boolean=false, isDistributionKey: Boolean = false): OMSDCalcBaseEntity = {  	
  	OMSDCalcBaseEntity(avg, currDistQty, UFMUtils.roundQtyToMoqBasedonPerc(remQty,  moq, ordFactor,reqPerc), moq, ordFactor, stores.filter(_.sid > 0),isPreferredSt=isPreferredSt, isDistributionKey=isDistributionKey)
  }
  

  def doAssignArticleCalcValues(calcBaseEnty: OMSDCalcBaseEntity) {
    log.info("logggggggggg"+calcBaseEnty.currDistQty)
    /* Set article info, back to ui entity */
    this.currDistQty_=(calcBaseEnty.currDistQty)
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
  
  /**
   * To execute the calculation routine
   */
  def doRunCalcRoutine(level: String, calcRoutine: OMSDCalcRoutine,reqPerc:Float=0f,isPreferredSt:Boolean=false, isDistributionKey: Boolean = false,isBoxArtCalCheck:Boolean=false,isBoxArtCalCheckforMoq:Boolean=false): Option[OMSDCalcBaseEntity] = {
    var cbEnty: Option[OMSDCalcBaseEntity] = None
    level match {
      case ARTICLE => {
        var inputParam = getCalcParamEntity(reqPerc,isPreferredSt, isDistributionKey=isDistributionKey)
        OMSDCalcRoutine.printStores(this.stores, "BEFORE CALC")
        doAssignArticleCalcValues(calcRoutine.doCalcForArticle(inputParam,isBoxArtCal=isBoxArtCalCheck,isBoxArtCalforMoq=isBoxArtCalCheckforMoq))        
     	OMSDCalcRoutine.printStores(this.stores, "AFTER CALC")
      }

      case _ => /* Nothing to do */
    } //end of level check.

    cbEnty
  } //end of doRunCalcRoutine

  /**
   * To set the rounded values for stores, based on moq and factor
   * This is commented because the rounding will be done when user enter the qty in st level itself..
   */
  /*def doRoundStDistValues() = {
    stores.foreach(stEnty => {
       implementing moq factor for the entered qty  
      if (this.ordFactor && stEnty.distQty > 0) {
        val resultMoq = UFMUtils.getRounded2MOQ(stEnty.distQty, moq, ordFactor)
        stEnty.distQty_=(resultMoq)
      } else {
        if (stEnty.distQty > 0 && stEnty.distQty < moq) {
          stEnty.distQty_=(moq)
        }
      }
    })
  }//end of doStValueRounded
*/  
  /**
   * This will be used when an article is refreshed in store view and not exists in DB.
   */
  def clearStoreQty():Unit = { stores.foreach(st => st.distQty_=(0f)) } 
  
  /**
   * To know whether any child/Store is updated or not.
   * @return true - if updated, false otherwise.
   */
  def isStoreUpdated() : Boolean = (stores.view.filter(_.changeType == StateChangeType.UPDATE).size > 0)
  
  /** To know whether any store is having qty. */
  def isStoreQtyExists(): Boolean = (stores.view.filter(st => st.distQty > 0f).size > 0)
  
  /** To know whether the article is updated by changing any of its childs (Stores) */
  def isArtleUpdated() = (this.changeType == StateChangeType.UPDATE ||  isStoreUpdated)
  
  /** To know whether, this art is fresh distribution or not -- If art status (distOrdStatus) is empty then it is fresh dist. */
  def isFreshDist():Boolean = (stores.view.filter(_.tid != -1l).size == 0 && divQty == 0f)
  
  def isSelectable: Boolean = (!this.distOrdStatus.isEmpty() && this.changeType != StateChangeType.DELETE && !this.distOrdStatus.equals(STATUS_EPR)
              && !this.distUpdStatus.equals(STATUS_PRE_DEL) && !this.distUpdStatus.equals(STATUS_DEL))
  
  def isAddedArticle: Boolean = stores.view.filter(_.distUpdStatus.equalsIgnoreCase(STATUS_ADD)).size > 0
  
  def isNewlyAddedArticle: Boolean = (getChangeType() == StateChangeType.ADD)
  
  val tidProjArtId =  ("\'"+ this.tid + ":" + this.projArtId + "\'")
  
  def getDistUpdStatus:String = {
    var result = (stores.filter(_.distUpdStatus.trim.nonEmpty).headOption match {
      case Some(x) => x.distUpdStatus
      case _ => "" })
      
      /* If store is having both EXP and UPD status then we need to set UPD to the article as updsatus*/  
    val stUpdStatusLi = stores.map(_.distUpdStatus)
    result match {
      case STATUS_EXP => if(stUpdStatusLi.contains(STATUS_UPD)) distUpdStatus_=(STATUS_UPD) else distUpdStatus_=(result)
      case _ => distUpdStatus_=(result)
    }  
    distUpdStatus
  } 
  
  
  /* To check for supplier communication.*/
  val lbStatus:ListBuffer[String] = new ListBuffer().+=(STATUS_UPD,STATUS_ADD,STATUS_PRE_DEL,STATUS_DAT_UPD)
  
  val isExportReq = () =>  {(((currDistQty + dbCurrDistQty) > 0f && getChangeType() == StateChangeType.ADD) || getChangeType() == StateChangeType.DELETE 
        		|| getChangeType() == StateChangeType.UPDATE || lbStatus.contains(getDistUpdStatus) || isDelDayChanged)}
  
  def isDelDayChanged = (distDelDay != null && orgDistDelDay != null && !DateUtil.isSameDay(distDelDay, orgDistDelDay))
}//end of OMSDArticleEntity