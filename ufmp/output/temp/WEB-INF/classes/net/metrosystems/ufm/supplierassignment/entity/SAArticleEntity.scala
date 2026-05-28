package net.metrosystems.ufm.supplierassignment.entity

import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.StateChangeType
import java.util.Date
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.common.calc.CalcBaseEntity
import net.metrosystems.ufm.common.calc.CalcDistributionEntity
import net.metrosystems.ufm.common.calc.CalcStoreEntity
import net.metrosystems.ufm.common.calc.CalcStoreBaseEntity
import net.metrosystems.ufm.common.calc.CalcOrderEntity
import net.metrosystems.ufm.common.calc.CalcRoutine
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.util.UFMUtils
import java.lang.{Boolean => JBoolean}

@serializable
case class SAArticleEntity(var artNr: Int,
  var varNr: Int,
  var gebiNr: Int,
  var subSys: Int,
  var proArtId: Int,
  var ordDay: Date,
  var delDay: Date,
  var merchGrp:String) extends StateChange {

  var sgNr = ""
  var _stockOrderQuantity = 0.0f
  var desc = ""
  var varDesc = ""
  var sortText = ""
  var sizeText = ""
  var promotion = ""
  var cbb = 0
  var suppNo = 0l
  var price: BigDecimal = 0.0
  var _wishQuantity = 0f
  var _orderQuantity = 0f
  var _quantityGap = 0f
  var mrp:Float = 0
  var vat:Float = 0
  var EK_MWST:Int = 0
  var hsn:String = null
  var cGST:Float = 0
  var sGST:Float = 0
  var iGST:Float = 0
  var cess:Float = 0
  var vkGebiNr:Int = 0
  var validFrom = new Date()
  var validTo = new Date()
  var validFrom_MD = new Date()
  var _IBCheck:Boolean=false
  var isIBCChanged:Boolean=false
def getIBCheck = _IBCheck
  def setIBCheck_=(value: Boolean): Unit = {
    if (merchGrp != "") {
      setChangeType(StateChangeType.UPDATE)
      isIBCChanged = true
    }
    _IBCheck = value
  }
  
  var _SPSMCheck:Boolean=false
def getSPSMCheck = _SPSMCheck
  def setSPSMCheck_=(value: Boolean): Unit = { 
    _SPSMCheck = value
  }
  
  def wishQuantity = _wishQuantity
  def orderQuantity = _orderQuantity
  def quantityGap = _quantityGap
  def stockOrderQuantity = _stockOrderQuantity

  var _supplierList = ListBuffer[SAOrderEntity]() //BBXD or PAXD 
  
  var sperrStatus = -1

  val dcList = ListBuffer[SADCEntity]()
  
  def _sperrStatus ()={if (dcList.filter(_.sperrStatus <2).isEmpty) 2 else 0}

   def avgWithSalesBundle = ArtVarGeb(artNr, varNr, vkGebiNr)
  
  /**
   * To set the calculation fields related to the dc's
   */
  def evaluateCalcFields(): Unit = {
    /** To set it for article */
    _wishQuantity = dcList.foldLeft(0f)(_ + _.wishQuantity)
    _orderQuantity = dcList.foldLeft(0f)(_ + _.orderQuantity)
    _stockOrderQuantity = dcList.foldLeft(0f)(_ + _.stockOrderQuantity)
    _quantityGap = (orderQuantity - wishQuantity)
  }

  def supplierList = _supplierList
  def supplierList_=(li: List[SAOrderEntity]): Unit = {
    _supplierList.clear()
    _supplierList.appendAll(li)
  }

  def avg = new ArtVarGeb(artNr, varNr, gebiNr)

  /**
   * To get the change type of an Art
   */
  override def getChangeType() = {
    if (isSupEntUpdated || isDcEntUpdated)
      this.setChangeType(StateChangeType.UPDATE)
    else if (isSupEntAdded)
      this.setChangeType(StateChangeType.ADD)
    this.changeType
  } //end of getChangeTyp

  def getPriceChangeType() = {
    if (isSupEntPriceUpdated)
      this.setChangeType(StateChangeType.UPDATE)
    this.changeType
  } //end of getPriceChangeType

  /**check Status updated at dc level*/
  def isSupEntUpdated = if (!supplierList.filter(_.getChangeType == StateChangeType.UPDATE).isEmpty) true else false //Bbxd or Paxd order entity

  /**check price updated at dc level*/
  def isSupEntPriceUpdated = if (!supplierList.filter(_._is_Bubp_Chng).isEmpty) true else false //Bbxd or Paxd order entity

  /**check Status Added at dc level*/
  def isSupEntAdded = if (!supplierList.filter(_.getChangeType == StateChangeType.ADD).isEmpty) true else false //Bbxd or Paxd order entity

  /**check Status Added at store level*/
  def isDcEntUpdated = if (!dcList.filter(_.getChangeType == StateChangeType.UPDATE).isEmpty) true else false

  /**find any store updated or not*/
  def isStoreUpdated(): Boolean = {
    var isUpdated = false
    dcList.foreach(ele => {
      isUpdated = (ele.stores.view.filter(_.getChangeType == StateChangeType.UPDATE).size > 0)
      if (isUpdated) return isUpdated
    })
    isUpdated
  } //end of isStoreUpdated

  /**
   * To get the CalcBaseEntity for an article which will be used to send as a parameter for calculation routine.
   * 1 Means BBXD or PAXD , 0 means stock order(By default)
   */
  def getCalcParamEntity(ordEnty: SAOrderEntity): CalcBaseEntity = {
    val lbCalcDistEnty = ListBuffer[CalcDistributionEntity]()
    dcList.foreach(dcEnty => {

      /**Check each dc have required  supplier or not*/
      dcEnty.supplierList.filter(_.supplierNo == ordEnty.supplierNo).foreach(supEnty => {
        /** Prepare Stores List, First */
        val lbCalcStEnty = ListBuffer[CalcStoreEntity]()
        /** Only update stores will be added */
        dcEnty.stores.foreach(stEnty => lbCalcStEnty.append(getCalcStoreEnty(ordEnty, stEnty))) //end of st for.

        val cdEnty = CalcDistributionEntity(ordEnty.supplierNo, dcEnty.dcNo, dcEnty.dcMoq, dcEnty.dcOrderFactor, dcEnty.wishQuantity, dcEnty.orderQuantity, ordEnty.orderQuantity,
          Some(getCalcOrderEntities(ordEnty, dcEnty)), Some(lbCalcStEnty.toList), getCalcOrdMap(dcEnty), dcEnty.isCalcRequired)
        /** Prepare the list of DCs, Next */
        lbCalcDistEnty.append(cdEnty)
      })
    })
    CalcBaseEntity(avg, new Date(), wishQuantity, ordEnty.orderQuantity, ordEnty.orderQuantity, lbCalcDistEnty.toList, ordEnty.supplierNo, ordEnty.orderNo.toLong, true, ordEnty.getOrderType)
  } //end of getCalcParamEntity

  /**
   * To get the CalcBaseEntity for a given dc which will be used to send as a parameter for calc routine.
   * This CalcBaseEntity will contain only one dc information which has given as a parameter.
   * ordMode 1 is BBXD/PAXD and 0 is Stock order
   */
  def getDcCalcParamEntity(dcNo: Int, ordEnty: SAOrderEntity,iskey: Boolean = false, map: Map[Int, Float] = null): CalcBaseEntity = {
    val lbCalcDistEnty = ListBuffer[CalcDistributionEntity]()
     var ls: ListBuffer[Int] = null
    var sum = 0f
    val dcEnty = dcList.filter(_.dcNo == dcNo).head
    /** Prepare Stores List, First */
    val lbCalcStEnty = ListBuffer[CalcStoreEntity]()
    /** Only update stores will be added */
    if (iskey) {
          ls =  dcEnty.stores.filter { x => map.contains(x.storeHierLfd)  }.map { x => x.storeHierLfd }
          sum = map.filter { p => ls.contains(p._1) }.foldLeft(0f)((a, b) => (a + b._2))
        }
    dcEnty.stores.foreach(stEnty => lbCalcStEnty.append(getCalcStoreEnty(ordEnty, stEnty,if(iskey && ls.contains(stEnty.storeHierLfd)) UFMUtils.getStoreDistPercentage(map.getOrElse(stEnty.storeHierLfd,0), sum)else 0f))) //end of st for.

    val cdEnty = CalcDistributionEntity(ordEnty.supplierNo, dcEnty.dcNo, dcEnty.dcMoq, dcEnty.dcOrderFactor, dcEnty.wishQuantity, dcEnty.orderQuantity, ordEnty.orderQuantity,
      Some(getCalcOrderEntities(ordEnty, dcEnty)), Some(lbCalcStEnty.toList), getCalcOrdMap(dcEnty), dcEnty.isCalcRequired)
    /** Prepare the list of DCs, Next */
    lbCalcDistEnty.append(cdEnty)
    CalcBaseEntity(avg, new Date(), wishQuantity, ordEnty.orderQuantity, ordEnty.orderQuantity, lbCalcDistEnty.toList, ordEnty.supplierNo, ordEnty.orderNo.toLong, true, ordEnty.getOrderType,isKeyDist=iskey)
  } //end of getDCCalcParamEntity

  /**Calculation Routine at Store level*/
  def getStCalcParamEntity() = {
    val reqDcLb = dcList.filter(_.getChangeType() == StateChangeType.UPDATE)
    reqDcLb.foreach(dcEnty => {
      /**Only changed stores are involved in calculation */
      dcEnty.stores.filter(_.getChangeType() == StateChangeType.UPDATE).foreach(_.evaluateCalcFields())
      dcEnty.evaluateCalcFields()
      /**calculate all store's quantity and assigned the DC*/
      calcDcLevelQty(dcEnty)
      /**set Stock Rem Qty for each stock order*/
       dcEnty.stockList.foreach(enty => {enty.tempRemainingQuantity_=(enty.remainingQuantity - (enty.orderQuantity - enty.dbStockQuantity))})
    })
    evaluateCalcFields()
    /**Calculate the assigned quantity at art level*/
    calcArtLevelQty()
  }

  /**Calculate all the assigned quantity */
  def calcArtLevelQty(): Unit = {
    supplierList.foreach(ele => {
      var sum = 0f
      dcList.foreach(dcEnty => {
        /**calculate all Dc's quantity and assigned the Art*/
        val qtyOpt = dcEnty.supplierList.filter(_.supplierNo == ele.supplierNo).headOption
        qtyOpt.isDefined match {
          case true => sum += qtyOpt.get.orderQuantity
          case _ =>
          /**Nothing to do*/
        }
      })
      ele._orderQuantity_=(sum)
    })
  }

  /**Calculate all the assigned quantity */
  private def calcDcLevelQty(dcEnty: SADCEntity) = {
    //dcEnty.supplierList.foreach(ele => ele._orderQuantity_=(calcSuppQty(ele.supplierNo, dcEnty.stores.filterNot(_.fixed))))
    //Need to check above and below change
    dcEnty.supplierList.foreach(ele => ele._orderQuantity_=(calcSuppQty(ele.supplierNo, dcEnty.stores)))
    dcEnty.stockList.foreach(ele => {
      val oldQty = ele.orderQuantity
      val qty = (calcStockQty(ele.orderNo.toLong, dcEnty.stores))
      ele._orderQuantity_=(qty)
      /**Finding exact changed stock order*/
      ele.setChangeType(StateChangeType.UPDATE)
    })
  }

  /**Calculate all stores assigned stock order quantity*/
  private def calcSuppQty(suppNo: Int, stLb: ListBuffer[SAStoreEntity]): Float = {
    var sum = 0f
    stLb.foreach(st => {
      val qtyOpt = st.supplierList.filter(_.supplierNo == suppNo).headOption
      qtyOpt.isDefined match {
        case true => sum += qtyOpt.get.orderQuantity
        case _ =>
        /**Nothing to do*/
      }
    })
    sum
  }

  /**Calculate all stores assigned order quantity*/
  private def calcStockQty(orderNo: Long, stLi: ListBuffer[SAStoreEntity]): Float = {
    var sum = 0f
    stLi.foreach(st => {
      val qtyOpt = st.stockList.filter(_.orderNo.toLong == orderNo).headOption
      qtyOpt.isDefined match {
        case true => sum += qtyOpt.get.orderQuantity
        case _ =>
        /**Nothing to do*/
      }
    })
    sum
  }

  /**
   * To execute the calculation routine
   */
  def doRunCalcRoutine(level: String, calcRoutine: CalcRoutine, saOrd: SAOrderEntity = null, dcNo: Int = -1,iskey:Boolean =false,map:Map[Int,Float]=null): Option[CalcBaseEntity] = {
    var cbEnty: Option[CalcBaseEntity] = None
    level match {
      case RootAppConstants.ARTICLE => {
        var inputParam = getCalcParamEntity(saOrd)
        log.debug(level + " : " + dcNo)
        log.debug(" INPUT At Art Level:")
        printCalcEntity(inputParam)
        cbEnty = Some(calcRoutine.doCalcForArticle(inputParam))
        log.debug(" CALCULATED ENTY: ")
        printCalcEntity(cbEnty.get)
        doAssignCalcValues(cbEnty.get)
      }
      case RootAppConstants.DC => {
        var inputParam = getDcCalcParamEntity(dcNo, saOrd,iskey=iskey,map=map)
        log.debug(level + " : " + dcNo)
        log.debug(" INPUT At DC Level:")
        printCalcEntity(inputParam)
        cbEnty = Some(calcRoutine.doCalcForDC(inputParam))
        log.debug(" CALCULATED ENTY: ")
        printCalcEntity(cbEnty.get)
        doAssignCalcValues(cbEnty.get)
      }
      case RootAppConstants.STORE => {
        log.debug(level + " : " + dcNo)
        log.debug(" INPUT:")
        printStEntity()
        getStCalcParamEntity()
        log.debug(" CALCULATED ENTY: ")
        printStEntity()
      }
      case _ =>
      /**Nothing to do*/
    } //end of level check.

    cbEnty
  } //end of doRunCalcRoutine

  /**
   * To reset the values to this article after calculation
   */
  def doAssignCalcValues(calcBaseEnty: CalcBaseEntity): Unit = {
    /** Call respective DCs to set the calculation values */
    val ordKey = calcBaseEnty.ordTyp match {
      case 1 => calcBaseEnty.suppNr
      case 0 => calcBaseEnty.orderNo
    }
    calcBaseEnty.distEntity.foreach(calcDcEnty => doAssignDcCalcValues(calcBaseEnty.ordTyp, ordKey, calcDcEnty))
    calcArtLevelQty()
    evaluateCalcFields()
  } //end of assign values 

  /**
   * To reset the values to DC after calculation
   */
  def doAssignDcCalcValues_old(ordTyp: Int, calcDcEnty: CalcDistributionEntity): Unit = {
    /** Set article info, back to ui entity */
    val reqDCOption = dcList.filter(_.dcNo == calcDcEnty.dcNr).headOption
    reqDCOption match {
      case Some(x) => {
        val reqDC = reqDCOption.get
        calcDcEnty.ordInfo match {
          case Some(x) => {
            val calcOrd = calcDcEnty.ordInfo.get.head
            /** To set the store info from calculation routine */
            calcDcEnty.storeInfo.getOrElse(List()).foreach(calcStEnty =>
              reqDC.stores.filter(_.sid == calcStEnty.storeId).foreach(stEnty => {
                ordTyp match {
                  case 1 => stEnty.supplierList.filter(_.supplierNo == calcStEnty.suppNr).foreach(_.orderQuantity_=(calcStEnty.dist1))
                  case 0 => stEnty.stockList.filter(_.orderNo.toLong == calcStEnty.orderNo).foreach(_.orderQuantity_=(calcStEnty.dist1))
                  case _ =>
                  /**Nothing to do*/
                }
                stEnty.evaluateCalcFields
              }))
            calcDcLevelQty(reqDC)
            reqDC.evaluateCalcFields()
          }
          case _ =>
          /**Nothing to do*/
        }
      }
      case _ =>
      /**Nothing to do*/
    }
  } //end of assign values 

  /**
   * To reset the values to DC after calculation
   */
  def doAssignDcCalcValues(ordTyp: Int, ordKey: Long, calcDcEnty: CalcDistributionEntity): Unit = {
    /** Set article info, back to ui entity */
    val reqDCOption = dcList.filter(_.dcNo == calcDcEnty.dcNr).headOption
    reqDCOption match {
      case Some(x) => {
        val reqDC = reqDCOption.get
        val stDistOption = calcDcEnty.ordStMap.get(ordKey)
        stDistOption match {
          case Some(x) => {
            val lstDistSt = stDistOption.get
            reqDC.stores.foreach(stEnty => {
              val stDist = lstDistSt.filter(_.storeId == stEnty.sid)
              if (stDist.size > 0) {
                ordTyp match {
                  case 1 => stEnty.supplierList.filter(_.supplierNo == ordKey).foreach(_.orderQuantity_=(stDist.head.dist1))
                  case 0 => stEnty.stockList.filter(_.orderNo.toLong == ordKey).foreach(_.orderQuantity_=(stDist.head.dist1))
                  case _ =>
                  /**Nothing to do*/
                }
              }
              stEnty.evaluateCalcFields
            })
          }
          case _ =>
          /**Nothing to do*/
        }
        calcDcLevelQty(reqDC)
        reqDC.evaluateCalcFields()
      }
      case _ =>
      /**Nothing to do*/
    }
  } //end of assign values 

  /**
   * To get the required StockAssignDCEntity
   */
  def getDC(dcNo: Int, dcEntities: ListBuffer[SADCEntity]): Option[SADCEntity] = {
    var result: Option[SADCEntity] = None
    val reqDC = dcEntities.filter(_.dcNo == dcNo)
    if (reqDC.length > 0) result = Some(reqDC(0))
    result
  } //end of getDC

  /**
   * Convert the store entity to calculation store entity
   */
  def getCalcStoreEnty(saOrdEnty: SAOrderEntity, stEnty: SAStoreEntity,sharePerc:Float=0f) = {
    val pDist = stEnty.getPreviousDist(saOrdEnty)
    CalcStoreEntity(stEnty.sid, stEnty.fixed, stEnty.wishQuantity, stEnty.wishQuantity, 0f, 0f, 0f, pDist, pDist, 0f, 0f, 0f, saOrdEnty.supplierNo, stEnty.dcNo, saOrdEnty.orderNo.toLong,shareValue=sharePerc)
  }

  /**Get order map based on level and order type*/
  def getCalcOrdMap_old1(ordEnty: SAOrderEntity, dcEnty: SADCEntity): HashMap[Int, List[CalcStoreBaseEntity]] = {
    var hmCalcOrdMap = HashMap[Int, List[CalcStoreBaseEntity]]() //bbxd/paxd or stock order
    ordEnty.levelMode match {
      case RootAppConstants.ARTICLE | RootAppConstants.DC => {
        ordEnty.orderType match {
          case "BBSU" | "DSD" => {
            /**Get the BBXD/PAXD order for a particular supplier*/
            val reqSuppList = dcEnty.xdOrdMap.values.flatten.filter(_.supplierNo == ordEnty.supplierNo).toList
            reqSuppList.groupBy(_.supplierNo).map(ele => hmCalcOrdMap.+=(ele._1.toInt -> getCalcStoreBaseEntities(ListBuffer().++=(ele._2)).toList))
          }
          case "STOC" => {
            /**Get the Stock order for a particular order*/
            val reqStkList = dcEnty.stkOrdMap.values.flatten.filter(_.orderNo == ordEnty.orderNo).toList
            reqStkList.groupBy(_.orderNo).map(ele => hmCalcOrdMap.+=(ele._1.toInt -> getCalcStoreBaseEntities(ListBuffer().++=(ele._2)).toList))
          }
          case _ =>
          /**Nothing to do*/
        }
      }
      case _ =>
      /**Nothing to do*/
    }
    hmCalcOrdMap
  }

  /**Get order map based on level and order type*/
  def getCalcOrdMap_old(ordEnty: SAOrderEntity, dcEnty: SADCEntity): HashMap[Int, List[CalcStoreBaseEntity]] = {
    var hmCalcOrdMap = HashMap[Int, List[CalcStoreBaseEntity]]() //bbxd/paxd or stock order
    ordEnty.levelMode match {
      case RootAppConstants.ARTICLE | RootAppConstants.DC => {
        ordEnty.orderType match {
          case "BBSU" | "DSD" => {
            /**Get the BBXD/PAXD order for a particular supplier*/
            val reqSuppList = dcEnty.xdOrdMap.values.flatten.filter(_.supplierNo != ordEnty.supplierNo).toList
            reqSuppList.groupBy(_.supplierNo).map(ele => hmCalcOrdMap.+=(ele._1.toInt -> getCalcStoreBaseEntities(ListBuffer().++=(ele._2)).toList))
            val reqStkList = dcEnty.stkOrdMap.values.flatten.filter(_.orderQuantity > 0).toList
            reqStkList.groupBy(_.orderNo).map(ele => hmCalcOrdMap.+=(ele._1.toInt -> getCalcStoreBaseEntities(ListBuffer().++=(ele._2)).toList))
          }
          case "STOC" => {
            val reqSuppList = dcEnty.xdOrdMap.values.flatten.filter(_.orderQuantity > 0).toList
            reqSuppList.groupBy(_.supplierNo).map(ele => hmCalcOrdMap.+=(ele._1.toInt -> getCalcStoreBaseEntities(ListBuffer().++=(ele._2)).toList))
            /**Get the Stock order for a particular order*/
            val reqStkList = dcEnty.stkOrdMap.values.flatten.filter(_.orderNo != ordEnty.orderNo).toList
            reqStkList.groupBy(_.orderNo).map(ele => hmCalcOrdMap.+=(ele._1.toInt -> getCalcStoreBaseEntities(ListBuffer().++=(ele._2)).toList))
          }
          case _ =>
          /**Nothing to do*/
        }
      }
      case _ =>
      /**Nothing to do*/
    }
    hmCalcOrdMap
  }

  /**Get order map based on level and order type*/
  def getCalcOrdMap(dcEnty: SADCEntity): HashMap[Long, List[CalcStoreBaseEntity]] = {
    var hmCalcOrdMap = HashMap[Long, List[CalcStoreBaseEntity]]() //bbxd/paxd or stock order
    /**Get the BBXD/PAXD order for a particular supplier*/
    val reqSuppList = dcEnty.xdOrdMap.values.flatten.toList
    reqSuppList.groupBy(_.supplierNo).map(ele => hmCalcOrdMap.+=(ele._1.toLong -> getCalcStoreBaseEntities(ListBuffer().++=(ele._2)).toList))
    /**Get the Stock order for a particular order*/
    val reqStkList = dcEnty.stkOrdMap.values.flatten.toList
    reqStkList.groupBy(_.orderNo).map(ele => hmCalcOrdMap.+=(ele._1.toLong -> getCalcStoreBaseEntities(ListBuffer().++=(ele._2)).toList))
    hmCalcOrdMap
  }

  /**Prepare the calculate base entities*/
  def getCalcStoreBaseEntities(stsEntities: ListBuffer[SAOrderEntity]) = stsEntities.map(ele => CalcStoreBaseEntity(ele.sid.toInt, ele.orderQuantity, 0f, 0f, 0f))

  /**prepare calculate order entity, 1 means BBXD or PAXD , 0 means stock order*/
  def getCalcOrderEntity(ord: SAOrderEntity, dcNo: Int) = CalcOrderEntity(ord.orderNo.toLong, new Date(), ord.orderQuantity, 0f, ord.orderQuantity, ord.orderQuantity, ord.supplierNo, dcNo, ord.getOrderType)

  /**prepare calculate order entities, 1 means BBXD or PAXD , 0 means stock order*/
  def getCalcOrderEntities(ordEnty: SAOrderEntity, dcEnty: SADCEntity): List[CalcOrderEntity] = {
    val calcOrdEnty = ListBuffer[CalcOrderEntity]()
    calcOrdEnty.+=(getCalcOrderEntity(ordEnty, dcEnty.dcNo))
    /**Remaining stock of other orders are Zero*/
    ordEnty.orderType match {
      case "BBSU" | "DSD" => {
        calcOrdEnty.++=:(dcEnty.supplierList.filter(ele => ele.orderQuantity > 0f && ele.supplierNo != ordEnty.supplierNo).map(ord => CalcOrderEntity(ord.orderNo.toLong, new Date(), ord.orderQuantity, ord.orderQuantity, ord.orderQuantity, 0f, ord.supplierNo, dcEnty.dcNo, 1)))
        calcOrdEnty.++=:(dcEnty.stockList.filter(ele => ele.orderQuantity > 0f).map(ord => CalcOrderEntity(ord.orderNo.toLong, new Date(), ord.orderQuantity, ord.orderQuantity, ord.orderQuantity, 0f, ord.supplierNo, dcEnty.dcNo)))
      }
      case "STOC" => {
        calcOrdEnty.++=:(dcEnty.supplierList.filter(ele => ele.orderQuantity > 0f).map(ord => CalcOrderEntity(ord.orderNo.toLong, new Date(), ord.orderQuantity, ord.orderQuantity, ord.orderQuantity, 0f, ord.supplierNo, dcEnty.dcNo, 1)))
        calcOrdEnty.++=:(dcEnty.stockList.filter(ele => ele.orderQuantity > 0f && ele.orderNo != ordEnty.orderNo).map(ord => CalcOrderEntity(ord.orderNo.toLong, new Date(), ord.orderQuantity, ord.orderQuantity, ord.orderQuantity, 0f, ord.supplierNo, dcEnty.dcNo)))
      }
    }
    calcOrdEnty.toList
  }

  /** To print the values, for testing */
  def printCalcEntity(cbe: CalcBaseEntity): Unit = {
    log.debug("********************* CalcBaseEntity for ARTICLE:" + cbe.avg + "For SA: " + cbe.isSACalc + "****************************")
    log.debug(" AVG:" + cbe.avg + "\t" + "\t" + cbe.wishQty + "\t" + cbe.distQty + "\t" + cbe.remQty + "\t" + cbe.orderNo + "\t" + cbe.suppNr + "\t" + cbe.ordTyp)
    cbe.distEntity.foreach(dc => {
      log.debug("=============================================================================================")
      log.debug("  DC:" + dc.dcNr + "  INFO: " + dc.moq + "\t" + dc.moqFlag + "\t" + dc.wishQty + "\t" + dc.distQty + "\t" + dc.remQty)
      dc.ordInfo.getOrElse(List()).foreach(ord => log.debug("Dc level ord: " + ord.orderNo + "\t" + ord.suppNr + "\t" + ord.deliveryDate + "\t" + ord.orderedStock + "\t" + ord.physicalStock + "\t" + ord.assignedStock + "\t" + ord.remStock + "\t" + ord.dcNr))
      dc.storeInfo.getOrElse(List()).foreach(st => {
        log.debug("   st: " + st.storeId + "\t" + st.wish + "\t" + st.dist + "\t" + st.dist1 + "\t" + st.dist2 + "\t" + st.dist3 + "\t" + st.dist4 + "\t" + st.orderNo)
      })
      for ((clcOrdId, lbCalcSpEnty) <- dc.ordStMap) {
        lbCalcSpEnty.foreach(split => log.debug("   sp:" + clcOrdId + "\t" + split.storeId + "\t" + split.dist1 + "\t" + split.dist2 + "\t" + split.dist3 + "\t" + split.dist4))
      } //end of ordSt map iteration.
      var dcAssQty = dc.ordStMap.foldLeft(0f)((a, b) => a + b._2.foldLeft(0f)((c, d) => c + (d.dist1 + d.dist2 + d.dist3 + d.dist4)))
      log.debug(" DC:" + dc.dcNr + " assQty:" + dcAssQty + " isCalcRequired:" + dc.isCalcRequired)
    })
  } //end of print operation

  /** To print the values, for testing */
  def printStEntity(): Unit = {
    log.debug("********************* ARTICLE:" + avg + "For Store level caluclation" + "****************************")
    log.debug(" AVG:" + avg + "\t" + "\t" + wishQuantity + "\t" + orderQuantity + "\t" + stockOrderQuantity)
    supplierList.foreach(ordAtArt => log.debug("Art level Supplier ord:" + ordAtArt.orderQuantity + "\t" + ordAtArt.orderNo + "\t" + ordAtArt.supplierNo))
    dcList.foreach(dc => {
      log.debug("=============================================================================================")
      log.debug("  DC:" + dc.dcNo + "  INFO: " + dc.dcMoq + "\t" + dc.dcOrderFactor + "\t" + dc.wishQuantity + "\t" + dc.orderQuantity + "\t" + dc.stockOrderQuantity)
      dc.supplierList.foreach(ord => log.debug("Dc level Supp  ord: " + ord.orderNo + "\t" + ord.orderQuantity + "\t" + ord.supplierNo + "\t" + ord.orderQuantity + "\t" + dc.dcNo + "\t" + ord.getOrderType))
      dc.supplierList.foreach(ord => log.debug("Dc level Stock ord: " + ord.orderNo + "\t" + ord.orderQuantity + "\t" + ord.supplierNo + "\t" + ord.orderQuantity + "\t" + dc.dcNo + "\t" + ord.getOrderType))
      dc.stores.foreach(st => {
        log.debug("   st: " + st.sid + "\t" + st.wishQuantity + "\t" + st.orderQuantity + "\t" + st.stkOrdQty)
        st.supplierList.foreach(ord => log.debug("Store level Supp  ord: " + ord.orderNo + "\t" + ord.orderQuantity + "\t" + ord.supplierNo + "\t" + ord.orderNo + "\t" + ord.orderQuantity + "\t" + dc.dcNo + "\t" + ord.getOrderType))
        st.supplierList.foreach(ord => log.debug("Store level Stock ord: " + ord.orderNo + "\t" + ord.orderQuantity + "\t" + ord.supplierNo + "\t" + ord.orderQuantity + "\t" + ord.orderQuantity + "\t" + dc.dcNo + "\t" + ord.getOrderType))
      })
      log.debug(" DC:" + dc.dcNo + " ordQty:" + orderQuantity + " isCalcRequired:" + dc.isCalcRequired)
    })
  } //end of print operation
  
  
  def isQuantityGapBalanced()={    
   quantityGap>=0&&dcList.forall(_.isQuantityGapBalanced)
  }
  
  def quantityGapForDisplay()={
    if(isQuantityGapBalanced){
      quantityGap
    }else{      
      dcList.filter(!_.isQuantityGapBalanced).foldLeft(0f)(_+_.quantityGapForDisplay)      
    }
  }
    

}
@serializable
case class SATempEntity(var avg: ArtVarGeb, var supNo: Int)