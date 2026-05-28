package net.metrosystems.ufm.ordermaintenance.stocdist.entity

import java.lang.{ Boolean => JBoolean }
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants.{ STATUS_ADD, STATUS_EXP, STATUS_UPD, STATUS_EPR, STATUS_PRE_DEL, STATUS_DEL, STATUS_DAT_UPD }
import net.metrosystems.ufm.ordermaintenance.stocdist.OMSDCalcRoutine
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.stockassignment.entity.StockOrderEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignStoreEntity
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.stockassignment.entity.SplitEntity
import net.metrosystems.ufm.common.calc._

/**
 * An entity which holds omsd article information.
 */
@serializable
case class OMSDArticleOrderEntity(var sgNr: Int, var art: Int, var variant: Int, var gebi: Int, var ufmOrdPrice: Float, var ordNo: Int, var moq: Float, var ordFactor: JBoolean, var distDelDay: Date, var distOrdDay: Date, var phyQty: Option[Float], var ordQty: Float, var distQty: Float, var projArtId: Int // , var stEntities: ListBuffer[OMSDStoreEntity] = new ListBuffer() 
, var orderList: ListBuffer[OMSDArticleEntity] = new ListBuffer(), var ordStMap: HashMap[Long, ListBuffer[SplitEntity]] = new HashMap()) extends StateChange {
  /* Prepare the avg object */
  def avg = new ArtVarGeb(art, variant, gebi)
  var merchGrp: String = ""
  var cbb = 0
  var subSysNo = 0
  var artDesc = ""
  var promo = ""
  var sortText = ""
  var sizeText = ""
  var mmsBubp: BigDecimal = 0
  var availQty = 0f
  var projId = 0l
  var projVLId = 0l
  var distUpdStatus = ""
  var distOrdStatus: String = ""

  var currDistQty = 0f
  var stDistQty = 0f
  var dcno: Int = 5555
  var remQty: Float = 0
  
  var kgPiece : Int      = 0
  /** To get/set the KGPIECE value  */
  def getKgPiece = kgPiece
  def setKgPiece_= (value: Int): Unit = {   
    kgPiece = value
  }
  
  var _currDistQtytemp:Float = 0f
  def currDistQtytemp = _currDistQtytemp
  def currDistQtytemp_=(f: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _currDistQtytemp = f
  }
  
   var _IBCheck:Boolean=false
def getIBCheck = _IBCheck
  def setIBCheck_=(value: Boolean): Unit = {
    if(merchGrp!="")
     setChangeType(StateChangeType.UPDATE)
    _IBCheck = value
  }

  var is1StAddArtcile = false
  var isSelected: Boolean = false
  var isSelectable: Boolean = false
  var artBlockingCode = ""
  var tabIndex = 0
  var _packingType=""
  //  var maxAllowedQty : Option[Float] = None

  // var oldDistDelDay: Date = null
  //  var orgDistDelDay: Date = null

  lazy val _stores = ListBuffer[OMSDStoreEntity]()
  var dbCurrDistQty = 0f

  val ARTICLE = "ARTICLE"
  val STORE = "STORE"

  var oldDistDelDay: Date = null
  var orgDistDelDay: Date = null
  var distBestellTyp: String = null
  var artStatus: String = ""
  private var _reqPerc = 0f

  def reqPerc = _reqPerc
  def reqPerc__=(f: Float): Unit = {
    _reqPerc = f
  }
 /** To get/set the required packing type */
  def packingType = _packingType
  def packingType_=(value: String): Unit = {   
    _packingType = value
  }   
  def evaluateFields() = {
    remQty_=(getDCRemStock(orderList))
  }

  /**
   * To get the remaining stock of a DC
   */
  def getDCRemStock(ordLi: ListBuffer[OMSDArticleEntity]): Float = {
    var remStock = 0f
    ordLi.foreach(ele => {
      /* Only selected order list has to be considered */
      ele.phyQty.isDefined match {
        case false => { remStock += (ele.ordQty - ele.distQty) }
        case true => {
          /* If rem.stock is 0 also remove the distQty */
          remStock += (ele.phyQty.get - ele.distQty)
        }
      }
    })
    remStock
  } //end of getDCRemStock

  def stores = _stores
  def stores_=(lb: ListBuffer[OMSDStoreEntity]): Unit = {
    _stores.clear()
    _stores.appendAll(lb)

    this.dbCurrDistQty_=(stores.foldLeft(0f)(_ + _.orgDistQty))
  }

  def divQty = if (stores.headOption != None) stores.head.divQty else 0f
  
  
  /**
   * To set the calculation field values, initially.
   */
  def evaluateCalcFields(): Unit = {
    orderList.foreach(ele => ele.evaluateCalcFields)
    currDistQty_=(orderList.flatMap(_.stores).foldLeft(0f)(_ + _.distQty))
    distQty_=(orderList.flatMap(_.stores).foldLeft(0f)(_ + _.distQty))
    orderList.map(ele=> ele.remQty_=(ele.remQty))
    remQty_=(orderList.foldLeft(0f)(_ + _._remQty))
    stores_=(orderList.flatMap(ele => ele._stores).groupBy(_.hier_lfd).map(ele => getStoreEntity(ele._2)).to[ListBuffer])
    /* Set the article distributed update status, by fetching store upd status */
    getDistUpdStatus
  } //end of evaluateCalcFields

  def getStoreEntity(stList: ListBuffer[OMSDStoreEntity]) = {
    val stEntity = UFMUtils.deepCopy(stList.head)
    stEntity.distQty1 = stList.foldLeft(0f)(_ + _.distQty1)
    stEntity.currDist_=(stEntity.distQty1) 
    stEntity.orgDistQty = stList.foldLeft(0f)(_ + _.orgDistQty)
    stList.map(ele=> ele.currDist_=(ele.distQty1))
    stEntity
  }

  /**
   * To get the change type of an article.
   */
  override def getChangeType() = {
    if (this.isFreshDist() && this.isStoreQtyExists()) {
      this.resetChangeType; this.setChangeType(StateChangeType.ADD)
    } else if (this.isStoreUpdated()) {
      this.setChangeType(StateChangeType.UPDATE)
    }
    this.changeType
  } //end of getChangeType

  def doAssignArticleCalcValues(calcBaseEnty: OMSDCalcBaseEntity) {
    /* Set article info, back to ui entity */
    this.currDistQty_=(calcBaseEnty.currDistQty)
    this.stores_=(calcBaseEnty.stLi)
    evaluateCalcFields()
  }

  /**
   * This will be used when an article is refreshed in store view and not exists in DB.
   */
  def clearStoreQty(): Unit = { stores.foreach(st => st.distQty_=(0f)) }

  /**
   * To know whether any child/Store is updated or not.
   * @return true - if updated, false otherwise.
   */
  def isStoreUpdated(): Boolean = (stores.view.filter(_.changeType == StateChangeType.UPDATE).size > 0)

  /** To know whether any store is having qty. */
  def isStoreQtyExists(): Boolean = (stores.view.filter(st => st.distQty > 0f).size > 0)

  /** To know whether the article is updated by changing any of its childs (Stores) */
  def isArtleUpdated() = (this.changeType == StateChangeType.UPDATE || isStoreUpdated)

  /** To know whether, this art is fresh distribution or not -- If art status (distOrdStatus) is empty then it is fresh dist. */
  def isFreshDist(): Boolean = (stores.view.filter(_.tid != -1l).size == 0 && divQty == 0f)

  /* def isSelectable: Boolean = (!this.distOrdStatus.isEmpty() && this.changeType != StateChangeType.DELETE && !this.distOrdStatus.equals(STATUS_EPR)
              && !this.distUpdStatus.equals(STATUS_PRE_DEL) && !this.distUpdStatus.equals(STATUS_DEL))*/

  def isAddedArticle: Boolean = stores.view.filter(_.distUpdStatus.equalsIgnoreCase(STATUS_ADD)).size > 0

  def isNewlyAddedArticle: Boolean = (getChangeType() == StateChangeType.ADD)

  /*val tidProjArtId =  ("\'"+ this.tid + ":" + this.projArtId + "\'")*/

  def getDistUpdStatus: String = {
    var result = (stores.filter(_.distUpdStatus.trim.nonEmpty).headOption match {
      case Some(x) => x.distUpdStatus
      case _       => ""
    })

    /* If store is having both EXP and UPD status then we need to set UPD to the article as updsatus*/
    val stUpdStatusLi = stores.map(_.distUpdStatus)
    result match {
      case STATUS_EXP => if (stUpdStatusLi.contains(STATUS_UPD)) distUpdStatus_=(STATUS_UPD) else distUpdStatus_=(result)
      case _          => distUpdStatus_=(result)
    }
    distUpdStatus
  }

  /* To check for supplier communication.*/
  val lbStatus: ListBuffer[String] = new ListBuffer().+=(STATUS_UPD, STATUS_ADD, STATUS_PRE_DEL, STATUS_DAT_UPD)

  val isExportReq = () => {
    (((currDistQty + dbCurrDistQty) > 0f && getChangeType() == StateChangeType.ADD) || getChangeType() == StateChangeType.DELETE
      || getChangeType() == StateChangeType.UPDATE || lbStatus.contains(getDistUpdStatus) || isDelDayChanged)
  }

  def isDelDayChanged = (distDelDay != null && orgDistDelDay != null && !DateUtil.isSameDay(distDelDay, orgDistDelDay))

  /**
   * To get the CalcBaseEntity for an article which will be used to send as a parameter for calc routine.
   */
  def getCalcParamEntity(isForStore: Boolean = false, reqPerc: Float = 0f,isPreferredSt:Boolean=false, isDistributionKey:Boolean = false): CalcBaseEntity = {
    var lbCalcDistEnty = ListBuffer[CalcDistributionEntity]()
    /* Prepare List For Stores, First */
    var lbCalcStEnty = ListBuffer[CalcStoreEntity]()
    for (stEnty <- stores) {
      if (isForStore) {
        /* Only update stores will be added */
        if (stEnty.getChangeType == StateChangeType.UPDATE) lbCalcStEnty.append(getCalcStoreEnty(stEnty))
      } else {
        lbCalcStEnty.append(getCalcStoreEnty(stEnty))
      }
    } //end of st for.

    var lbCaclOrderEnty = ListBuffer[CalcOrderEntity]()
    for (ordEnty <- orderList) {
      // if(ordEnty.getChangeType != StateChangeType.DELETE && ordEnty.isSelected) {
      lbCaclOrderEnty.append(CalcOrderEntity(ordEnty.ordNo, ordEnty.stocDelDay,
        ordEnty.ordQty, ordEnty.distQty, ordEnty.phyQty.getOrElse(Float.NaN), ordEnty.remQty, 0, 5555, maxAllowedQty = ordEnty.maxAllowedQty))
      // } 
    } //end of order list for.

    var hmCalcOrdStMap = new HashMap[Long, List[CalcStoreBaseEntity]]()
    for ((ordId, lbSpEnty) <- ordStMap) {
      var lbCaclStBaseEnty = new ListBuffer[CalcStoreBaseEntity]()
      lbSpEnty.foreach(spEnty => lbCaclStBaseEnty.append(CalcStoreBaseEntity(spEnty.storeId, spEnty.dist1, spEnty.dist2, spEnty.dist3, spEnty.dist4)))
      hmCalcOrdStMap.+=(ordId.toLong -> lbCaclStBaseEnty.toList)
    } //end of for.

    val cdEnty = CalcDistributionEntity(0, dcno, moq, ordFactor, 0f, distQty, remQty,
      Some(lbCaclOrderEnty.toList), Some(lbCalcStEnty.toList), hmCalcOrdStMap, false)

    /* Prepare the list of DCs, Next */
    lbCalcDistEnty.append(cdEnty)

    val enty = CalcBaseEntity(avg, new Date(), 0f, currDistQty, remQty, lbCalcDistEnty.toList,isFromOMPrefSt=isPreferredSt, isKeyDist=isDistributionKey)
    //enty.isFromRecalc = isFromRecalc
    enty
  } //end of getCalcParamEntity

  /**
   * To get the CalcBaseEntity for a given dc which will be used to send as a parameter for calc routine.
   * This CalcBaseEntity will contain only one dc information which has given as a parameter.
   */
  def getDCCalcParamEntity(dcNo: Int): CalcBaseEntity = {
    var lbCalcDistEnty = ListBuffer[CalcDistributionEntity]()

    /* Prepare List For Stores, First */
    var lbCalcStEnty = ListBuffer[CalcStoreEntity]()
    for (stEnty <- stores) {
      lbCalcStEnty.append(getCalcStoreEnty(stEnty))
    } //end of st for.

    var lbCaclOrderEnty = ListBuffer[CalcOrderEntity]()
    for (ordEnty <- orderList) {
      if (ordEnty.getChangeType != StateChangeType.DELETE && ordEnty.isSelected) {
        lbCaclOrderEnty.append(CalcOrderEntity(ordEnty.ordNo, ordEnty.stocDelDay, ordEnty.ordQty, ordEnty.distQty, ordEnty.phyQty.getOrElse(0f), 0f, 0, dcno))
      }
    } //end of order list for.

    var hmCalcOrdStMap = new HashMap[Long, List[CalcStoreBaseEntity]]()
    for ((ordId, lbSpEnty) <- ordStMap) {
      var lbCaclStBaseEnty = new ListBuffer[CalcStoreBaseEntity]()
      lbSpEnty.foreach(spEnty => lbCaclStBaseEnty.append(CalcStoreBaseEntity(spEnty.storeId, spEnty.dist1, spEnty.dist2, spEnty.dist3, spEnty.dist4)))
      hmCalcOrdStMap.+=(ordId.toLong -> lbCaclStBaseEnty.toList)
    } //end of for.

    lbCalcDistEnty.append(CalcDistributionEntity(0, dcno, moq, ordFactor, 0f, currDistQty, remQty,
      Some(lbCaclOrderEnty.toList), Some(lbCalcStEnty.toList), hmCalcOrdStMap))

    CalcBaseEntity(avg, new Date(), 0f, currDistQty, remQty, lbCalcDistEnty.toList)
  } //end of getDCCalcParamEntity

  /**
   * To get the CalcBaseEntity for modified stores which will be used to send as a parameter for calc routine.
   */
  def getStoreCalcParamEntity: CalcBaseEntity = {
    var lbCalcDistEnty = ListBuffer[CalcDistributionEntity]()
    /* Prepare List For Stores, First */
    var lbCalcStEnty = ListBuffer[CalcStoreEntity]()
    for (stEnty <- stores) {
      if (stEnty.getChangeType == StateChangeType.UPDATE) {
        lbCalcStEnty.append(getCalcStoreEnty(stEnty))
      }
    } //end of st for.

    var lbCaclOrderEnty = ListBuffer[CalcOrderEntity]()
    for (ordEnty <- orderList) {
      if (ordEnty.getChangeType != StateChangeType.DELETE && ordEnty.isSelected) {
        lbCaclOrderEnty.append(CalcOrderEntity(ordEnty.ordNo, ordEnty.stocDelDay, ordEnty.ordQty, ordEnty.distQty, ordEnty.phyQty.getOrElse(0f), 0f, 0, dcno))
      }
    } //end of order list for.

    var hmCalcOrdStMap = new HashMap[Long, List[CalcStoreBaseEntity]]()
    for ((ordId, lbSpEnty) <- ordStMap) {
      var lbCaclStBaseEnty = new ListBuffer[CalcStoreBaseEntity]()
      lbSpEnty.foreach(spEnty => lbCaclStBaseEnty.append(CalcStoreBaseEntity(spEnty.storeId, spEnty.dist1, spEnty.dist2, spEnty.dist3, spEnty.dist4)))
      hmCalcOrdStMap.+=(ordId.toLong -> lbCaclStBaseEnty.toList)
    } //end of for.

    val cdEnty = CalcDistributionEntity(0, dcno, moq, ordFactor, 0f, currDistQty, remQty,
      Some(lbCaclOrderEnty.toList), Some(lbCalcStEnty.toList), hmCalcOrdStMap)
    /* Prepare the list of DCs, Next */
    lbCalcDistEnty.append(cdEnty)
    CalcBaseEntity(avg, new Date(), 0f, currDistQty, remQty, lbCalcDistEnty.toList)
  } //end of getCalcParamEntity

  /**
   * To execute the calculation routine
   */
  def doRunCalcRoutine(level: String, calcRoutine: CalcRoutine, dcNo: Int = -1, ords4NewToOld: Boolean = false, reqPerc: Float = 0f,isPreferredSt:Boolean=false, isDistributionKey:Boolean = false,isZeroMoq:Boolean=false,isBoxArtCalCheck:Boolean=false): Option[CalcBaseEntity] = {
  
    var cbEnty: Option[CalcBaseEntity] = None
    calcRoutine.reqPerc=reqPerc
    level match {
      case ARTICLE => {
        var inputParam = getCalcParamEntity(reqPerc = reqPerc,isPreferredSt=isPreferredSt, isDistributionKey = isDistributionKey)
        println(level + " : " + dcNo)
        println(" INPUT:")
        printCalcEntity(inputParam)
        cbEnty = Some(calcRoutine.doCalcForArticle(inputParam,isZeroMoq=isZeroMoq,isBoxArtCal=isBoxArtCalCheck))
        println(" CALCULATED ENTY: ")
        printCalcEntity(cbEnty.get)
        doAssignArticleCalcValues(cbEnty.get)
      }
      /* case DC => {
        var inputParam = getDCCalcParamEntity(dcNo)
        println(level + " : " + dcNo)        
        println(" INPUT:")
        printCalcEntity(inputParam)
        cbEnty = Some(calcRoutine.doCalcForDC(inputParam))    
        println(" CALCULATED ENTY: ")    
        printCalcEntity(cbEnty.get)       
        doAssignArticleCalcValues(cbEnty.get)           
      }*/
      case STORE => {
        var inputParam = getCalcParamEntity(false, reqPerc = reqPerc) //changed on 31st july for calc routine
        println(level + " : " + dcNo)
        println(" INPUT:")
        printCalcEntity(inputParam)
        cbEnty = Some(calcRoutine.doCalcForStore(inputParam, ords4NewToOld,isZeroMoq=isZeroMoq,isBoxArtCal=isBoxArtCalCheck))
        

        /* If rem.stock of article is positive and rem.stock of each DC is positive then only it assign the values 
         * to the original entity after calculation */
        if (cbEnty.get.remQty >= 0f && cbEnty.get.distEntity.filter(_.remQty < 0).size <= 0) {
          println(" CALCULATED ENTY: ")
          printCalcEntity(cbEnty.get)
          doAssignArticleCalcValues(cbEnty.get)
        } else {
          println(" Note: CALCULATED ENTY: But not assigned the calculated values to original entity as remQty < 0")
          printCalcEntity(cbEnty.get)
        }
      }
      case _ => /* Nothing to do */
    } //end of level check.

    cbEnty
  } //end of doRunCalcRoutine

  /**
   * To execute the calculation routine
   */
  def doRunCalcRoutineForNRS(level: String, calcRoutine: CalcRoutine, dcNo: Int = -1): Option[CalcBaseEntity] = {
    var cbEnty: Option[CalcBaseEntity] = None
    level match {
      case STORE => {
        var inputParam = getDCCalcParamEntity(dcNo)
        println(level + " : " + dcNo)
        println(" INPUT:")
        printCalcEntity(inputParam)
        cbEnty = Some(calcRoutine.doCalcForStore(inputParam))
        if (cbEnty.get.remQty >= 0f) {
          println(" CALCULATED ENTY: ")
          printCalcEntity(cbEnty.get)
          doAssignArticleCalcValues(cbEnty.get)
        }
      }
      case _ => /* Nothing to do */
    } //end of level check.

    cbEnty
  } //end of doRunCalcRoutine

  /**
   * To reset the values to this article after calculation
   */
  def doAssignArticleCalcValues(calcBaseEnty: CalcBaseEntity): Unit = {
    /* Set article info, back to ui entity */
    this.currDistQty_=(calcBaseEnty.distQty)
    remQty = calcBaseEnty.remQty
    //this.quantityGap_=(this.assQty - this.wishQty)
    /*orderList.foreach(ele=> calcBaseEnty.distEntity.head.ordInfo match  {
      case Some(x) => x.filter(_.orderNo == ele.ordNo).headOption match {
        case Some(ord) =>{ ele.distQty = ord.assignedStock;;ele.currDistQty = ord.assignedStock; ele.remQty_=(ord.remStock) }
        case None => 
      }
      case None => 
    })*/

    //this.evaluateCalcFields()
    /* Call respective DCs to set the calculation values */
    calcBaseEnty.distEntity.foreach(calcDcEnty => doAssignDCCalcValues(calcDcEnty))
  } //end of assign values 

  /**
   * To reset the values to DC after calculation
   */
  def doAssignDCCalcValues(calcDCEnty: CalcDistributionEntity): Unit = {
    /* Set article info, back to ui entity */
    /* var reqDCOption = Some(dcno)
    if(!reqDCOption.isEmpty) return 
      var reqDC = reqDCOption.get*/

    /* Set dc info, back to ui entity */
    currDistQty_=(calcDCEnty.distQty)
    distQty_=(calcDCEnty.distQty)
    remQty_=(calcDCEnty.remQty)
    //reqDC.quantityGap_=(reqDC.assQty - reqDC.wishQty)   

    /* To set the calculation required status */
    //reqDC.isCalcRequired_=(calcDCEnty.isCalcRequired)   

    /* To set the store info from calc to store in respective dc */
    calcDCEnty.storeInfo.getOrElse(List()).foreach(calcSTEnty =>
      stores.filter(_.hier_lfd == calcSTEnty.storeId).map(stEnty => {
        stEnty.distQty1_=(calcSTEnty.dist1)
        stEnty.distQty2_=(calcSTEnty.dist2)
        stEnty.distQty3_=(calcSTEnty.dist3)
        stEnty.distQty4_=(calcSTEnty.dist4)
        stEnty.distQty_=(stEnty.distQty1 + stEnty.distQty2 + stEnty.distQty3 + stEnty.distQty4)
		stEnty.currDist_=(stEnty.distQty)  
        //stEnty.quantityGap_=(stEnty.assQty - stEnty.wishQty)
      }))

    /* To set the order info from calc to respective order entity */
    calcDCEnty.ordInfo.getOrElse(List()).foreach(calcOrdEnty =>
      orderList.filter(_.ordNo == calcOrdEnty.orderNo).map(ele => { ele.distQty = calcOrdEnty.assignedStock }))

    /* To set the order info from calc to respective order entity */
    for ((clcOrdId, calcSpEntyLi) <- calcDCEnty.ordStMap) {
      var hmOrdIdStLi = ordStMap.filter(_._1 == clcOrdId)
      hmOrdIdStLi.nonEmpty match {
        case true => { /* Existing order id */
          var spEntyLi = hmOrdIdStLi.head._2
          var missingSpEntyLi = ListBuffer[SplitEntity]()
          calcSpEntyLi.foreach(calcSpEnty => {
            val reqSpEntyLi = spEntyLi.filter(_.storeId == calcSpEnty.storeId)
            reqSpEntyLi.isEmpty match {
              case true => { /* Not existing store, it is added by calc routine, Fix as part of IM20757505 */
                val addedSplit = SplitEntity(calcSpEnty.storeId, calcSpEnty.dist1, calcSpEnty.dist2, calcSpEnty.dist3, calcSpEnty.dist4, 0, hmOrdIdStLi.head._1.toInt)
                addedSplit.setChangeType(StateChangeType.ADD)
                println("ADDED SPLIT ENTITY:" + addedSplit)
                missingSpEntyLi.append(addedSplit)
              }
              case false => { /* Existing Store, assign calculated values */
                if (reqSpEntyLi.size > 1) println(" Duplicate Store Exists in OrdID:" + clcOrdId + " STORE:" + calcSpEnty.storeId)
                else {
                  val reqSpEnty = reqSpEntyLi.head
                  reqSpEnty.dist1 = calcSpEnty.dist1
                  reqSpEnty.dist2 = calcSpEnty.dist2
                  reqSpEnty.dist3 = calcSpEnty.dist3
                  reqSpEnty.dist4 = calcSpEnty.dist4
                }
              }
            }
          })

          /* Set the SplitEnity which are added by calc routine to the respective map */
          if (missingSpEntyLi.nonEmpty) hmOrdIdStLi.head._2.appendAll(missingSpEntyLi)
        } //end of empty check.

        case false => { /* Not existing order, this can not be happen */ }

      }
      var hmOrdList = orderList.filter(_.ordNo == clcOrdId)
      hmOrdList.nonEmpty match {
        case true => {
          calcSpEntyLi.foreach(calcSpEnty => {
            hmOrdList.head.stores.filter(_.hier_lfd == calcSpEnty.storeId).headOption match {
              case Some(x) => {
                x.distQty1 = calcSpEnty.dist1//;x.orgDistQty= calcSpEnty.dist1
                x.distQty2 = calcSpEnty.dist2
                x.distQty3 = calcSpEnty.dist3
                x.distQty4 = calcSpEnty.dist4
                x.currDist_=(calcSpEnty.dist1)
                if(x.distQty != x.orgDistQty)x.setChangeType(StateChangeType.UPDATE)
              }
              case None =>
            }
          })
        }
        case false =>

      } //end of map check of each order.
      orderList.foreach(ele=>{ 
        ele.dbCurrDistQty_=(ele.stores.foldLeft(0f)(_+_.orgDistQty))
        ele.stDistQty_=(ele.stores.foldLeft(0f)(_+_.distQty) + ele.divQty)
        ele.currDistQty_=(ele.stores.foldLeft(0f)(_+_.distQty))
        //ele.distQty_=(ele.stores.foldLeft(0f)(_+_.distQty))
        })
        remQty= orderList.foldLeft(0f)(_ + _.remQty)
        availQty = remQty
      orderList.map(ele=> ele.availQty = availQty)
    } //end of ordSt map iteration.                          
  } //end of assign values   

  /* */
  /**
   * To get the required StockAssignDCEntity
   */ /*
  def getDC(dcNo: Int): Option[StockAssignDCEntity] = {
    var result: Option[StockAssignDCEntity] = None    
    val reqDC = dcEntities.filter(_.dcno == dcNo)
    if(reqDC.length > 0) result = Some(reqDC(0))    
    result
  }//end of getDC
*/
  /**
   * To get the CalcStoreEntity object based on the given StockAssignStoreEntity
   */
  def getCalcStoreEnty(stEnty: OMSDStoreEntity): CalcStoreEntity = {
    CalcStoreEntity(stEnty.hier_lfd, false, 0f,
      0, 0, 0, 0f,
      stEnty.currDist, stEnty.distQty1, stEnty.distQty2, stEnty.distQty3, stEnty.distQty4, 0, dcno,0,stEnty.BC, shareValue = stEnty.getStoreDistPercentage)
  }
  /*def isQuantityGapBalanced()={    
   quantityGap>=0&&dcEntities.forall(_.isQuantityGapBalanced)
  }
  
  def quantityGapForDisplay()={
    if(isQuantityGapBalanced){
      quantityGap
    }else{      
      dcEntities.filter(!_.isQuantityGapBalanced).foldLeft(0f)(_+_.quantityGapForDisplay)      
    }
  }*/

  /**
   * To get the assigned quantity of a given store.
   */
  def getStoreAssQty(sid: Int): Option[Float] = {
    var result: Option[Float] = None
    val reqStli = stores.filter(_.sid == sid)
    reqStli.nonEmpty match {
      case true  => result = Some(reqStli.head.distQty)
      case false => /* Do nothing */
    }
    result
  }

  /** To print the values, for testing */
  def printCalcEntity(cbe: CalcBaseEntity): Unit = {
    println("********************* CalcBaseEntity for ARTICLE:" + cbe.avg + " ****************************")
    println(" AVG:" + cbe.avg + "\t" + "\t" + cbe.wishQty + "\t" + cbe.distQty + "\t" + cbe.remQty)
    cbe.distEntity.foreach(dc => {
      println("====================================================================================")
      println("  DC:" + dc.dcNr + "  INFO: " + dc.moq + "\t" + dc.moqFlag + "\t" + dc.wishQty + "\t" + dc.distQty + "\t" + dc.remQty)
      dc.ordInfo.getOrElse(List()).foreach(ord => println("   ord: " + ord.orderNo + "\t" + ord.deliveryDate + "\t" + ord.orderedStock + "\t" + ord.physicalStock + "\t" + ord.assignedStock + "\t" + ord.remStock))
      dc.storeInfo.getOrElse(List()).foreach(st => println("   st: " + st.storeId + "\t" + st.wish + "\t" + st.dist + "\t" + st.dist1 + "\t" + st.dist2 + "\t" + st.dist3 + "\t" + st.dist4))
      for ((clcOrdId, lbCalcSpEnty) <- dc.ordStMap) {
        lbCalcSpEnty.foreach(split => println("   sp:" + clcOrdId + "\t" + split.storeId + "\t" + split.dist1 + "\t" + split.dist2 + "\t" + split.dist3 + "\t" + split.dist4))
      } //end of ordSt map iteration.
      var dcAssQty = dc.ordStMap.foldLeft(0f)((a, b) => a + b._2.foldLeft(0f)((c, d) => c + (d.dist1 + d.dist2 + d.dist3 + d.dist4)))
      println(" DC:" + dc.dcNr + " assQty:" + dcAssQty + " isCalcRequired:" + dc.isCalcRequired)
    })
  } //end of print operation.

  def getRounderRemQty={
     orderList.foldLeft(0f)((acc:Float, ord:OMSDArticleEntity)=>(acc + (if(ord.remQty > 0) UFMUtils.roundQtyToMoqBasedonPerc(ord.remQty, moq, ordFactor,reqPerc) else 0)))
  }
  
  def getRounderOrderRemQty={
     orderList.foldLeft(0f)((acc:Float, ord:OMSDArticleEntity)=>(acc + (if(ord.checkRemQty > 0) UFMUtils.roundQtyToMoqBasedonPerc(ord.checkRemQty, moq, ordFactor,reqPerc) else 0)))
  }
  
}//end of OMSDArticleEntity