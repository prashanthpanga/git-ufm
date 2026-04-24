package net.metrosystems.ufm.autoexport

import net.metrosystems.base.util.UFMLogger.log
import java.util.Date
import net.metrosystems.base.util.DateUtil
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.RootApp
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap
import scala.collection.JavaConversions._
import net.metrosystems.ufm.stockassignment.entity.StockAssignExportGlue
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.stockassignment.entity.StockAssignmentArticleGlue
import net.metrosystems.ufm.stockassignment.entity.StockAssignArtDcStGlue
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.ufm.stockassignment.entity.StockAssignExportCheckGlue
import net.metrosystems.ufm.stockassignment.entity.StockAssignArticleEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignSelectedEntity
import net.metrosystems.ufm.common.calc.CalcRoutine
import java.text.SimpleDateFormat
import org.joda.time.DateTime
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.stockassignment.entity.{ SplitEntity, StockAssignDCEntity, StockAssignStockDetailsEntity, StockAssignStockDetailsGlue, StockOrderEntity }
import net.metrosystems.ufm.suppliercommunication.email.MailUtility
import java.sql.CallableStatement
import net.metrosystems.ufm.suppliercommunication.email.FWMessage
import net.metrosystems.ufm.suppliercommunication.email.EmailConstants
import net.metrosystems.base.web.RootAppConstants
import java.sql.SQLException
import java.sql.Connection
import net.metrosystems.ufm.common.reports.ResourceLoader
import java.util.Locale
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderOperations
import net.metrosystems.ufm.stockassignment.entity.StockAssignExchangeArtEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignmentExchangeArtSearchGlue
import net.metrosystems.ufm.common.util.UFMUtils

class AutoExportSTAS {

  var calcRoutine = new CalcRoutine()
  /**set the current local*/
  val locale = new Locale(RootApp.defaultLocale.splitAt(2)._1, RootApp.defaultLocale.splitAt(2)._2)
  ResourceLoader.locale_=(locale)
  val proLoader = ResourceLoader
  def MoqPermap=RootApp.moqPercmap4AutoExport
  var autoSGNoRes = ""
  var autoArtNoRes = ""
  var autoArtNo: Boolean = _
  
  def autoExportCentralStock(autoExportEntity: AutoExportEntity){
     try {
      log.info("Start: STAS Export clicked"); val startTime = DateUtil.getLogTime
      val awq = false
      val swq = false
      val qg = ""
      val saExpGlue = new StockAssignExportGlue()
      val saADSGlue = new StockAssignArtDcStGlue()
      val saexpChkGlue = new StockAssignExportCheckGlue()
      val artGlue = new StockAssignmentArticleGlue()
      val awqBoolean = false
      val swqBoolean = false
      val qtyGap = ""
      val sgNo = ""
      val artNo = ""
      val subSysNo = ""
      val artDesc = ""
      val remStkCriteria = ""
      val selDc = ""
      var stasEmailSubject = new StringBuffer()
      var stasEmailBody= new StringBuffer()
      var date: java.util.Date = new java.util.Date();
      var emailClientMessages: HashMap[String, HashMap[String, String]] = null
      var exportGlue: AutoExportGlue = null
      def getAutoExportGlue(): AutoExportGlue = {
      if (exportGlue == null) exportGlue = new AutoExportGlue()
      exportGlue
      }
      getAutoExportGlue()
      val deliveryDate = new SimpleDateFormat("dd.MM.yyyy").format(autoExportEntity.delDate)
      date = autoExportEntity.corrDcDelDay
      val delDayDC = if (date != null) Some(date) else None

      var filterEty = StockAssignSelectedEntity(autoExportEntity.proId.toInt, autoExportEntity.proName, autoExportEntity.puar, autoExportEntity.ordDate,
        deliveryDate, autoExportEntity.cutOff.toString, awqBoolean, swqBoolean, qtyGap, sgNo, artNo, subSysNo, "", artDesc, remStkCriteria, selDc, delDayDC)
      val userId = "AutoExport" //To set the logged in user id
      filterEty.loggedInUserID_=(userId) //To set the logged in user id
      filterEty.excludeExpArticles = true
      filterEty.projetVlXdId_=(artGlue.getProjectVlXdId(autoExportEntity.proId.toInt))
      val ibcCheckedList = getAutoExportGlue().getIntrDayEntities(filterEty)
      ibcCheckedList.groupBy { ele => (ele.ordDate, ele.delDate, ele.projArtId, ele.dcNo) }.foreach { ele =>
        val check = getAutoExportGlue.deallow_unexp_stk_ibc(ele._2.head.ordDate, ele._2.head.delDate, ele._2.head.projArtId, ele._2.head.dcNo)
      }
      if(autoExportEntity.pushThrough){
       // var filterEty = getSelFilterEntity
        var stocOrdersForProj =ListBuffer[Long]()
        val preOrderOperations = new PreOrderOperations()
        var stAssExpGlue = new StockAssignExportGlue()
        val artList = saADSGlue.getArtDcStList(filterEty)
        val master = ListBuffer().++=(doInitialize(artList.values.toList, filterEty))               
        val masterList = master.filter(_.wishQty>0)
        //stAssExpGlue.addArtSuppForPushThrough(masterList)
        val result = preOrderOperations.InsertIntoTransitionTableSTASPUSH(masterList, filterEty, filterEty.loggedInUserID)
        stocOrdersForProj.++=(result._2)
        if(stocOrdersForProj.size >0) stAssExpGlue.updateGREForStocOrds(stocOrdersForProj.distinct) //For duplicate values removed
        
         val ibcCheckedList = stAssExpGlue.getIntrDayEntities4STAS(filterEty)
          val finalArtList = ibcCheckedList.filter(ele => ele.IBC_KZ)
          finalArtList.groupBy { ele => (ele.ordDate, ele.delDate, ele.projArtId, ele.dcNo) }.foreach { ele =>
            stAssExpGlue.deallow_unexp_stk_ibc(ele._2.head.ordDate, ele._2.head.delDate, ele._2.head.projArtId, ele._2.head.dcNo)
          }
        val remArticles = ibcCheckedList.filter { ele => (!ele.IBC_KZ) }
       /* val ibcArtList = masterList.filter(ele => ele._IBCheck)
        val xx = ibcArtList.flatMap(_.dcEntities).map(_._dcno).distinct*/
        var artLiOfNegRemStock = saexpChkGlue.doExportPreChecks(filterEty.projektID, filterEty.orderDay, DateUtil.getDate(filterEty.deliveryDaySID), filterEty.cutOffTime.toInt, filterEty.selDC)
        if (artLiOfNegRemStock.length <= 0 && (!remArticles.isEmpty)) {
          var expStatus = false
          expStatus = saExpGlue.doExport(filterEty)
          if (expStatus) {
            log.info("AUTO_EXPORT For Push STAS Project:" + autoExportEntity.proId + " for order Day:" + autoExportEntity.ordDate + " and Del Day:" + deliveryDate + " for CotTime:" + autoExportEntity.cutOff + " is exported successfully")
            if (!RootApp.glue.projStatusCheck(autoExportEntity.proId, autoExportEntity.cutOff)._2) RootApp.glue.UpdateAutoExpReleaseStatus(autoExportEntity.proId, autoExportEntity.cutOff, 3)
          }
        } else {
          RootApp.glue.UpdateAutoExpReleaseStatus(autoExportEntity.proId, autoExportEntity.cutOff, 4)
          val recInfo = " Project " + filterEty.projektID + " order date:" + filterEty.orderDay + " del Date:" + filterEty.deliveryDaySID + " cutoff:" + filterEty.cutOffTime + "is failed" + artLiOfNegRemStock.size 
          exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_AUTOEXPORT, recInfo, RootAppConstants.PRIORITY_ERROR, null)
          log.error("Export is not possible. Distribution Quantity > GR Quantity for the Articles:" + artLiOfNegRemStock.groupBy(_.avg).map(_._1.artNo + ","))
        
        }
        
      } else {
        val result = saADSGlue.getArtDcStList(filterEty)
        val master = ListBuffer().++=(doInitialize(result.values.toList, filterEty))
       if (RootApp.autoExportSTASHandleParam == 2) { autoArticleExchange(filterEty, master, saADSGlue); doSTASExport(filterEty) }
       if (RootApp.autoExportSTASHandleParam == 1 || RootApp.autoExportSTASHandleParam == 3) {
        val artListWithQtyGap = master.filter(!_.isQuantityGapBalanced())
        if (RootApp.autoExportSTASHandleParam == 3 && artListWithQtyGap.size > 0) {
          // implementation for the email triggering 
          var eMailAddress = getEmailIDFrmUserID(filterEty.puar)
          var userMailAdress = RootApp.autoExpStasFromMailID
          stasEmailSubject.append(proLoader.getKeyValParam("statsEmailSubject",autoExportEntity.proName))
          stasEmailBody.append(proLoader.getKeyVal("statsEmailBody")+"\n"+"\n")
          stasEmailBody.append(proLoader.getKeyValParam("statsEmailBody1", autoExportEntity.proName))
          stasEmailBody.append(" " + proLoader.getKeyValParam("statsEmailBodypart2", deliveryDate))
          stasEmailBody.append(" " + proLoader.getKeyValParam("statsEmailBodypart3", autoExportEntity.cutOff.toString()))
          emailClientMessages = HashMap[String, HashMap[String, String]]()
          var emailMessages = ListBuffer[String]()
          emailMessages = sendMailWithOutAttachment(stasEmailSubject.toString(), eMailAddress, "", userMailAdress, stasEmailBody.toString(), emailClientMessages)
          if (!emailMessages.isEmpty || emailMessages.size > 0)
            emailMessages.foreach(mesg => {
              exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_AUTOEXPORTEMAIL, mesg, RootAppConstants.PRIORITY_ERROR, null)
            })
          if (emailClientMessages.size > 0 && emailClientMessages.containsKey("email_successfully_send")) {
            if(!RootApp.glue.projStatusCheck(autoExportEntity.proId, autoExportEntity.cutOff)._2) RootApp.glue.UpdateAutoExpReleaseStatus(autoExportEntity.proId,autoExportEntity.cutOff,3)
             exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_AUTOEXPORTEMAIL, emailClientMessages.get("email_successfully_send").get("Email").toString(), RootAppConstants.PRIORITY_INFO, null)
          }
        } else if (RootApp.autoExportSTASHandleParam == 1 || (RootApp.autoExportSTASHandleParam == 3 && artListWithQtyGap.size == 0)) {

          if (artListWithQtyGap.size > 0) doFairshare4AutoExport(artListWithQtyGap, filterEty, artGlue)
          val liArts = new ListBuffer[StockAssignArticleEntity]
          artListWithQtyGap.foreach { x => if (x.changeType == StateChangeType.UPDATE || x.changeType == StateChangeType.ADD) liArts.+=(x) }
          log.info("Qty updated articles size" + liArts.size)
          if (liArts.size > 0) saADSGlue.doSync(liArts, filterEty)
          autoArticleExchange(filterEty, master, saADSGlue)
          doSTASExport(filterEty)
         }
      }
     }

      /**To perform the final Export  of the STAS project */
      def doSTASExport(filterEty: StockAssignSelectedEntity) {
        var expStatus = false
        /*To get negative remStock articles for UFM-295
         * again call fairshare calculatiion for negative articles
         *  and save those articles */
        val result = saADSGlue.getArtDcStList(filterEty)
        val master = ListBuffer().++=(doInitialize(result.values.toList, filterEty))
        val negArtList = mixedArtList(master)
        log.info("size of negative distribution articles" +negArtList.size)
        if (negArtList.size > 0) doFairshare4AutoExport(negArtList, filterEty, artGlue,isNegativeDist=true)
        val liArts = new ListBuffer[StockAssignArticleEntity]
        negArtList.foreach{ x => if (x.changeType == StateChangeType.UPDATE || x.changeType == StateChangeType.ADD) liArts.+=(x) }
        if (liArts.size > 0) saADSGlue.doSync(liArts, filterEty)
        /** Zero distribution for negative dist artciles when no stock */
        val zeroDistArtInNeativeArtList = liArts.filter(ele => (ele.wishQty >0 && ele.assQty ==0))  
        
        var artLiOfNegRemStock = saexpChkGlue.doExportPreChecks(filterEty.projektID, filterEty.orderDay, DateUtil.getDate(filterEty.deliveryDaySID), filterEty.cutOffTime.toInt, filterEty.selDC)
        if (artLiOfNegRemStock.length <= 0) {
          expStatus = saExpGlue.doExport(filterEty)
          if (expStatus) {
            log.info("AUTO_EXPORT STAS Project:" + autoExportEntity.proId + " for order Day:" + autoExportEntity.ordDate + " and Del Day:" + deliveryDate + " for CotTime:" + autoExportEntity.cutOff + " is exported successfully")
            if (!RootApp.glue.projStatusCheck(autoExportEntity.proId, autoExportEntity.cutOff)._2) RootApp.glue.UpdateAutoExpReleaseStatus(autoExportEntity.proId, autoExportEntity.cutOff, 3)
            log.info("Zero Distribution after negative stock distribution:" + zeroDistArtInNeativeArtList.groupBy(_.avg).map(_._1.artNo + ","))
          }
        } else {
          RootApp.glue.UpdateAutoExpReleaseStatus(autoExportEntity.proId, autoExportEntity.cutOff, 4)
          val recInfo = " Project " + filterEty.projektID + " order date:" + filterEty.orderDay + " del Date:" + filterEty.deliveryDaySID + " cutoff:" + filterEty.cutOffTime + "is failed" + artLiOfNegRemStock.size + zeroDistArtInNeativeArtList.size  + "Zero Distribution size"
          exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_AUTOEXPORT, recInfo, RootAppConstants.PRIORITY_ERROR, null)
          log.error("Export is not possible. Distribution Quantity > GR Quantity for the Articles:" + artLiOfNegRemStock.groupBy(_.avg).map(_._1.artNo + ","))
          log.info("Zero Distribution after negative stock distribution:" + zeroDistArtInNeativeArtList.groupBy(_.avg).map(_._1.artNo + ","))
          
        }
      }
   } catch { case e: Exception => { log.error("Stock Distribution Export failed, reason:", e) } }
   }
    
  /**To Initialize the articles list and add the stock orders to the articles entites*/
  def doInitialize(mList: List[StockAssignArticleEntity], filterEty: StockAssignSelectedEntity): List[StockAssignArticleEntity] = {
    var lbResultMaster = new ListBuffer[StockAssignArticleEntity]()
    var lbTempFilter = new ListBuffer[StockAssignArticleEntity]()
    try {
      if (mList != null && mList.size > 0) {
        log.info("No of articles (Inclu. dc and st) fetched from the DB:" + mList.size)
        mList.foreach(artEnty => {
          artEnty.dcEntities.foreach(dcEnty => {
            /* To set the selected order status of an order (will be used in StockDetails dialog),   * if it is not exists it will be deleted from orderList param */
            var exisOrdNoLi = dcEnty.ordStMap.keySet.toList
            dcEnty.orderList.foreach(ordEnty => {
              /* As dc always fetching all orders, here we are filtering it.   * if the order is not distributed it will not find the entry in the ordstmap,    * so remove that order from order list */
              if (!(exisOrdNoLi.contains(ordEnty.ordNo)) && ordEnty.getChangeType == StateChangeType.NONE) {
                log.info("Removed ordEnty"+ordEnty)
                dcEnty.orderList.-=(ordEnty)
              }
            })
          }) //end of each DC        
        }) //end of each article                  

        log.debug("Removing operation of orders of all dcs in all artilces are done")

        /* To initialize the calculation fields 
         * like wisQty, assQty, qtyGap, rem.stock. etc of dc and article*/
        mList.foreach(_.evaluateCalcFields)
        lbResultMaster.++=:(mList)
      } //end of existence check. 
    } catch {
      case e: Exception => log.error(" Aricle list (Inclu. dc and st) initialization failed:", e)
    }
    lbResultMaster.toList
  } //end of doInitialize

  /**To perform calculation routine for the seletced article */
  def performCalc4AutoExport(selectedArticle: StockAssignArticleEntity, calcRoutine: CalcRoutine, isNegativeDistAutoExp:Boolean =false): Unit = {
    log.debug("Calc routine begin")
    /* Article assigned value is changed, call the calc routine, on article level */
    selectedArticle.doRunCalcRoutine(selectedArticle.ARTICLE, calcRoutine, -1,reqPerc=selectedArticle.reqPerc,isFromAutoExport = true,isNegativeDistAutoExp=isNegativeDistAutoExp)
    log.debug("Calc routine ends")
    /* To set the calculation fields, based on the newly modified wish and assigned stock */
    selectedArticle.evaluateCalcFields
  }

  /**To perform the fair share logic for auto export process.*/
  def doFairshare4AutoExport(artList: ListBuffer[StockAssignArticleEntity], filterEntity: StockAssignSelectedEntity, artGlue: StockAssignmentArticleGlue, isNegativeDist: Boolean =false): Unit = {
    try {
      
      var artList1=artList.map(ele=>{
       ele.reqPerc__=( MoqPermap.get(filterEntity.projektID).get)
ele
      })

      val stockOrdList = artGlue.getStockOrderDetails(artList1, filterEntity)

      updateStockDetails(stockOrdList, artList1, filterEntity)
      artList1.foreach(artEle => {
        val assQty = artEle.assQty
        //issue calculation routine to clear all the distributions done by import or user by making assigned quantity to 0
        artEle.assQty = 0
        log.info("isNegativeDistfrom autoexport " +isNegativeDist)
        performCalc4AutoExport(artEle, calcRoutine,isNegativeDist)
        var qtyTobeRemoved = 0f
        artEle.dcEntities.foreach(dcEnty => {
          val remQty = dcEnty.assQty + dcEnty.remQty
          val wishQty = dcEnty.wishQty
          log.info(" Dc num" +dcEnty._dcno + "dc wishqty " +wishQty + "dc  remainining qty "  +remQty)          
       /*val dcAsstQty =dcEnty.stEntities.foldLeft(0f)(_ + _.akt_menge)
       if(isNegativeDist) qtyTobeRemoved = qtyTobeRemoved + (if (remQty >= dcAsstQty) 0 else dcAsstQty - remQty)
       else qtyTobeRemoved = qtyTobeRemoved + (if (remQty >= wishQty) 0 else wishQty - remQty)*/
        })
        log.info("quantity to be removed from assqty " +qtyTobeRemoved)
        /*if(isNegativeDist) artEle.assQty = assQty - qtyTobeRemoved
        else*/ 
        artEle.assQty = if (artEle.wishQty > assQty) artEle.wishQty - qtyTobeRemoved else assQty
        //      issue the calculation routine to perform fair share distributions
        artEle.isFromRecalc = true
        performCalc4AutoExport(artEle, calcRoutine,isNegativeDist)
        artEle.isFromRecalc = false
        log.info("Autoexport Stas" +artEle.artNo + " " + artEle.varNo + " " + artEle.bundleNo + " " + artEle.wishQty + " " + artEle.assQty + " rem Qty "+ artEle.remQty)

      })
    } catch {
      case ex: Exception => log.error("doFairshare4AutoExport failed ", ex)
    }
  }

  /**To update the stock orders list which are recently created*/
  def updateStockDetails(ordersList: ListBuffer[StockAssignStockDetailsEntity], artList: ListBuffer[StockAssignArticleEntity], filterEntity: StockAssignSelectedEntity) = {
    /* Footer of the table, to show calculated values */
    /* ufmPrice is initialized to empty as it is not required to show average price */
    val bbxdLeadTime: Int = RootApp.bbxdLeadTime.toInt
    val deliveryDateToStore = DateUtil.toSqlDate(filterEntity.deliveryDaySID)

    artList.foreach(artEntity => {
      artEntity.dcEntities.foreach(dcEntity => {
        val stockOrdersList = ordersList.filter(order => {
          val deliveryDay = new DateTime(if (order.deliveryDay == null) null else order.deliveryDay)
          (order.artNr == artEntity.artNo && order.varNr == artEntity.varNo && order.gebiNr == artEntity.bundleNo && order.dcNr == dcEntity.dcno &&
            (deliveryDay.minusDays(bbxdLeadTime).isBefore(new DateTime(deliveryDateToStore)) || deliveryDay.minusDays(bbxdLeadTime).withTimeAtStartOfDay().equals(new DateTime(deliveryDateToStore).withTimeAtStartOfDay())))
        })

        var openStock = 0f; var assigned = 0f;
        try {
          var selectedOrderList = new ListBuffer[StockOrderEntity]()
          stockOrdersList.filter(_.isSelected).foreach(stockAssignmentstockDetailsEntity => {
            var selectedOrderEntity = new StockOrderEntity(ArtVarGeb(stockAssignmentstockDetailsEntity.artNr, stockAssignmentstockDetailsEntity.varNr, stockAssignmentstockDetailsEntity.gebiNr),
              stockAssignmentstockDetailsEntity.dcNr, /*QC19351 sasdEnty.vlHLfd */ 0, stockAssignmentstockDetailsEntity.vorbestArtId, stockAssignmentstockDetailsEntity.tid, stockAssignmentstockDetailsEntity.orderNo, stockAssignmentstockDetailsEntity.deliveryDay,
              stockAssignmentstockDetailsEntity.suppNo, stockAssignmentstockDetailsEntity.orderQuantity, (if (stockAssignmentstockDetailsEntity.physicalStock == None) Float.NaN else stockAssignmentstockDetailsEntity.physicalStock.get),
              stockAssignmentstockDetailsEntity.assignedStock, /*QC19351 sasdEnty.nnbp */ 0f, stockAssignmentstockDetailsEntity.ordArtId, true)
            selectedOrderEntity.setChangeType(StateChangeType.ADD)
            selectedOrderList.append(selectedOrderEntity)
          })
         selectedOrderList= selectedOrderList.filter(x => (dcEntity.orderList.groupBy(_.ordNo).contains(x.ordNo) || (!dcEntity.orderList.groupBy(_.ordNo).contains(x.ordNo) && x.remStock() > 0)))
      
          //var parent = stockAssignmentScreen.stockAssignDCPanel
          /** To set the calcRequired status in selected DC entity */
          setCalculationRequiredStatus(selectedOrderList, dcEntity)

          /* Capture the state of a selected order in DC */
          dcEntity.orderList.foreach(existingOrderEntity => {
            if (!selectedOrderList.exists(orderEntity => orderEntity.ordNo == existingOrderEntity.ordNo)) {
              //   existing order is de-selected 
              if (existingOrderEntity.getChangeType == StateChangeType.ADD) {
                //   de-selected and it is having ADD status 
                dcEntity.orderList.-=(existingOrderEntity)
              } else {
                existingOrderEntity.isSelected_=(false)
                setOrderDistributionQuantity(existingOrderEntity, dcEntity)
                existingOrderEntity.setChangeType(StateChangeType.DELETE)
              }
            } else {
              existingOrderEntity.isSelected_=(true)
              if (existingOrderEntity.getChangeType == StateChangeType.DELETE)
                existingOrderEntity.setChangeType(StateChangeType.NONE)
            }
          })

          //     Remaining newly selected orders will be added with StateChangeType ADD 
          selectedOrderList.foreach(selectedOrder => {
            if (!dcEntity.orderList.exists(orderEntity => orderEntity.ordNo == selectedOrder.ordNo)) {
              //Get the new split entities, either from MD or for existing store of that DC 
              dcEntity.ordStMap.+=(selectedOrder.ordNo -> getSplitEntitiesForNewOrder(dcEntity, selectedOrder))
              selectedOrder.isSelected_=(true)
              dcEntity.orderList.append(selectedOrder)
            }
          })

          /* Set the + sign for remstock if required */
          dcEntity.canSelAddlStock_=(false)

          /* Recalculate the calculation fields of an article entity */
          artEntity.evaluateCalcFields()
          /* To set the state change type of a selected article */
          artEntity.setChangeType(StateChangeType.UPDATE)

          /* To check the status of change type, remove this later */
          dcEntity.orderList.foreach(ele => {
            var selectedStatus = "()"; if (ele.isSelected) selectedStatus = "(X)";
            log.debug(ele.ordNo + selectedStatus + ele.getChangeType + "  DistQty:" + ele.distQty)
          })
          dcEntity.ordStMap.foreach(mapEle => {
            log.debug(mapEle._1 + "  " + mapEle._2.foldLeft(0f)((splitsAssignedQuantity, splitEntity) => splitsAssignedQuantity + (splitEntity.dist1 + splitEntity.dist2 + splitEntity.dist3 + splitEntity.dist4)))
          })
          /* end of check prints */

          /* Get the total assigned qty only when the stock is distributed to this article only from all selected orders */
          var assignedQuantityToArticle = getAssignedQuantity(dcEntity, selectedOrderList)

          /* If orders are changed, QC_14170 related fix */
          if (dcEntity.isCalcRequired) {
            var remainingQuantity = dcEntity.remQty
            var totalAssignedQuantity = dcEntity.stEntities.foldLeft(0f)((assignedQuantity, storeEntity) => (assignedQuantity + storeEntity.assQty))
            log.info("Total Assigned Quantity:" + totalAssignedQuantity + " Assigned QuantityToArticle:" + assignedQuantityToArticle + " RemainingQuantity" + remainingQuantity)
            log.info("TotalAssignedQuantity - (assigned + remaminingQty):" + (totalAssignedQuantity - (assignedQuantityToArticle + remainingQuantity)))
            if ((assignedQuantityToArticle + remainingQuantity) < totalAssignedQuantity) {
              log.info("Remaining Stock is not enough to distribute the store assigned quantities, show store view" + (totalAssignedQuantity - (assignedQuantityToArticle + remainingQuantity)))
              //parent.getMainPage.showInfoMsg(parent.getMainPage.getKeyVal("remStockNotEnough") + (totalAssignedQuantity - (assignedQuantityToArticle + remainingQuantity)), target)
              /* Orders are chenged so we need to set the status of all stores to update, before call the calculation */
              artEntity.setStoreUpdateStatus()
            } else {
              if ((dcEntity.wishQty > dcEntity.assQty) && (dcEntity.wishQty <= (assignedQuantityToArticle + remainingQuantity))) {
                /* Automatic distribution has to be done and do calculate for DC, the total available qty is sufficient for store wish */
                log.info("Automatic DC distibution[Total available quantity is sufficient for store wish], Wish:" + dcEntity.wishQty + " Assigned:" + dcEntity.assQty)
                dcEntity.assQty_=(dcEntity.wishQty)
                doRunCalcRoutine1(artEntity, artEntity.DC, dcEntity.dcno)

              } else if ((dcEntity.wishQty > dcEntity.assQty) && (dcEntity.wishQty > (assignedQuantityToArticle + remainingQuantity))) {
                /* Automatic distribution has to be done and do calculate for DC */
                log.info("Automatic  DC distibution [Total available qty is not sufficient for store wish], Wish:" + dcEntity.wishQty + " Assigned:" + dcEntity.assQty)
                dcEntity.assQty_=(dcEntity.assQty + remainingQuantity)
                doRunCalcRoutine1(artEntity, artEntity.DC, dcEntity.dcno)
              } else {
                log.info("Rem Stock is enough to distribute the store assigned quantities, show article view")
                /* Orders are chenged so we need to set the status of all stores to update, before call the calculation */
                artEntity.setStoreUpdateStatus()
                /* Run calc routine at store level, if the assigned quantity is sufficient */
                artEntity.doRunCalcRoutine(artEntity.STORE, calcRoutine)

              }

              /* As calc is already done, set the calc status of that DC is false */
              dcEntity.isCalcRequired_=(false)
            } //end of available stock check.
          } //end of orders changed status
          artEntity.evaluateCalcFields()
          log.debug("The order selection modified status:" + dcEntity.isCalcRequired)
          /* close the model window */

        } catch {

          case e: Throwable => {
            log.error("updateStockDetails failed ", e)
          }
        }
      })
    })

  }

  /**
   * Run the calculation routine, and update the values accordingly.
   */
  def doRunCalcRoutine1(selectedArticle: StockAssignArticleEntity, level: String, dcNo: Int = -1): Unit = {
    /* Call the calculation routine here and to the respective operations.*/
    log.debug("Calc routine begin")
    /* Article assigned value is changed, call the calc routine, on article level */
    selectedArticle.doRunCalcRoutine(level, calcRoutine, dcNo)
    log.debug("Calc routine ends")
    /* To set the calculation fields, based on the newly modified wish and assigned stock */
    selectedArticle.evaluateCalcFields

    //   MBO: Not needed  as the add is done on other place
    //    populateChildRecords(target, selectedArticle)
  } //end of doRunCalcRoutine 

  /**
   * To know whether the given order exists in ordStMap,
   * Note:- If the order is not exists in orderList it might exists in ordStMap,
   * to maintain the tid of existing records this is necessary.
   */
  def doesOrderExistsInMap(dcEntity: StockAssignDCEntity, orderEntity: StockOrderEntity): Boolean = dcEntity.ordStMap.get(orderEntity.ordNo) != None

  /**
   * To get the split entities list buffer for a selected article.
   */
  def getSplitEntitiesForNewOrder(dcEntity: StockAssignDCEntity, orderEntity: StockOrderEntity): ListBuffer[SplitEntity] = {
    /* To get the list of split entities, of stores which are available in that DC 
  	 * with zero assigned quantities */
    var splitEntityList = new ListBuffer[SplitEntity]()

    /* The tid of order entity will become tid_lief of split entity, that is distribution record 2nd table.*/
    if (doesOrderExistsInMap(dcEntity, orderEntity)) {
      dcEntity.stEntities.foreach(storeEnty => {
        var existSplitEntityOption = getExistingSplit(storeEnty.hier_lfd, dcEntity, orderEntity)
        if (existSplitEntityOption != None) {
          var existSpEnty = existSplitEntityOption.get
          /* To get the existing tid of a record, we fetched from ordStMap */
          splitEntityList.append(SplitEntity(storeEnty.hier_lfd, 0f, 0f, 0f, 0f, existSpEnty.tid, orderEntity.tid))
        } else {
          splitEntityList.append(SplitEntity(storeEnty.hier_lfd, 0f, 0f, 0f, 0f, -1, orderEntity.tid))
        }
      })
    } else {
      dcEntity.stEntities.foreach(storeEntity => { splitEntityList.append(SplitEntity(storeEntity.hier_lfd, 0f, 0f, 0f, 0f, -1, orderEntity.tid)) })
    } //end of existing order in ordStMap check.

    splitEntityList

  }

  def getExistingSplit(storeHierLfd: Int, dcEntity: StockAssignDCEntity, orderEntity: StockOrderEntity): Option[SplitEntity] = {
    var existSplitEntity: Option[SplitEntity] = None
    existSplitEntity = dcEntity.ordStMap.get(orderEntity.ordNo).get.find(_.storeId == storeHierLfd)
    existSplitEntity
  }

  /**
   * If any order is de-selected, already distributed quantity to the stores has to be removed
   * from the existing value of an order
   */
  def setOrderDistributionQuantity(existingOrderEntity: StockOrderEntity, dcEntity: StockAssignDCEntity): Unit = {
    var lbSpEnty = dcEntity.ordStMap.getOrElse(existingOrderEntity.ordNo, new ListBuffer())
    val totalAssQty = lbSpEnty.foldLeft(0f)((splitsAssQty, spEnt) => splitsAssQty + (spEnt.dist1 + spEnt.dist2 + spEnt.dist3 + spEnt.dist4))
    existingOrderEntity.distQty_=(existingOrderEntity.distQty - totalAssQty)
  }

  /**
   * To know whether the orders are changed by the user or not.
   */
  def setCalculationRequiredStatus(selectedStockOrders: ListBuffer[StockOrderEntity], dcEntity: StockAssignDCEntity): Unit = {
    var isCalculationRequired = false
    if (!dcEntity.isCalcRequired) {
      // Remaining newly selected orders will be added with StateChangeType ADD 
      selectedStockOrders.foreach(selOrder => {
        if (orderChanged(dcEntity.orderList, selOrder.ordNo)) {
          isCalculationRequired = true
        }
      })

      if (!isCalculationRequired && (selectedStockOrders.size < dcEntity.orderList.filter(_.isSelected).size)) {
        isCalculationRequired = true
      }

      if (!dcEntity.isCalcRequired && isCalculationRequired) {
        dcEntity.isCalcRequired_=(isCalculationRequired)
      }
    } //end of check box selection check.  	
  }

  /**
   * To know whether the given order number is exists in a given list.
   * In any one of the following scenarios is true it will return true.
   * 1. Earlier the given order is not selected
   * 2. The given order is selected newly
   */
  def orderChanged(stockOrdersList: ListBuffer[StockOrderEntity], selOrdNo: Int): Boolean = {
    ((stockOrdersList.filter(order => (order.ordNo == selOrdNo && order.isSelected == false)).size > 0) ||
      (stockOrdersList.filter(order => (order.ordNo == selOrdNo)).size == 0))
  }

  /**
   * To get the assigned quantity for an article of a selected orders.
   */
  def getAssignedQuantity(selectedDCEntity: StockAssignDCEntity, selectedOrders: ListBuffer[StockOrderEntity]): Float = {
    var assignedQuantity = 0f
    selectedOrders.foreach(selectedOrder => {
      assignedQuantity = assignedQuantity + selectedDCEntity.ordStMap.getOrElse(selectedOrder.ordNo, new ListBuffer[SplitEntity]()).foldLeft(0f)(_ + _.dist1)
    })
    assignedQuantity
  } //end of getAssignedQty
  
  
 /** Send Mail without Attachment */

  def sendMailWithOutAttachment( subject: String, eMailAddress: String, toName: String, from: String, message: String, clientMessage: HashMap[String, HashMap[String, String]]): ListBuffer[String] = {
    var msgs = ListBuffer[String]()
    try {
      initMailUtility
      if (eMailAddress != null && eMailAddress.trim().length() > 0) {
        val fm = FWMessage(eMailAddress, from, subject, message, null, null, null)
        /*documentMessage.setTo(eMailAddress)
        documentMessage.from_=(from)
        documentMessage.setSubject(subject)
        documentMessage.setText(message)*/
        msgs = MailUtility.createAndSend(fm, false)
        if (msgs != null && msgs.isEmpty) clientMessage.++=(HashMap("email_successfully_send" -> HashMap("Name" -> toName, "Email" -> eMailAddress, "Subject" -> subject)))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("sendMailWithAttachment failed of SCGlue")
        throw sqlE
      }
      case e: Exception => {
        log.error("sendMailWithAttachment failed of SCGlue")
        throw e
      }
    } finally {

    }
    msgs
  } //end of sendMailWithAttachment
  
    def initMailUtility(): Unit = {
    try {
      val mailSmtpHost = RootApp.isMailSmtpHost
      if (mailSmtpHost == null || mailSmtpHost.length() < 1 || mailSmtpHost.equalsIgnoreCase("N"))
        log.error("initMailUtility has failed of SCGlue")
      else {
        System.setProperty(EmailConstants.MAIL_SMTP_HOST, mailSmtpHost)
        MailUtility.mailService(mailSmtpHost)
      }
    } catch {
      case e: Exception =>
        log.error("initMailUtility has failedof SCGlue")
        throw e
    }
  }
   
  /**
   * gets email id of the purchasearea by passing eksg as an arguement
   */

  def getEmailIDFrmUserID(eksgId:Int) = {
    val con = RootApp.datasource.getConnection()
    var rsEmailId: java.sql.ResultSet = null
    var pstmt: java.sql.PreparedStatement = null
    var puarMailAddress=new String()
    try {
      pstmt = con.prepareStatement(getEmailIDPuarLevelQry)
      pstmt.setInt(1, eksgId)
      rsEmailId = pstmt.executeQuery()
      log.debug("Get Email ID purchase area level Query:\n" + getEmailIDPuarLevelQry)
      if (rsEmailId != null && rsEmailId.next()) puarMailAddress = rsEmailId.getString(1)
    } catch {
      case e: Exception => {
        log.error("Error While Retriving the User Mail Address!" ,e)
      }
    } finally {
      if (rsEmailId != null) rsEmailId.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    puarMailAddress
  }

  /*To get negative remStock articles for UFM-295*/
  def mixedArtList(artList: ListBuffer[StockAssignArticleEntity]): ListBuffer[StockAssignArticleEntity] = {
    var result: ListBuffer[StockAssignArticleEntity] = new ListBuffer[StockAssignArticleEntity]()
    result ++= artList.filter(ele =>(ele.assQty>0 || ele.wishQty>0)).map(eleArt => {
      eleArt.dcEntities.flatMap(eleDC => eleDC.orderList
        .map(eleOrd => if (eleOrd.remStock() < (-eleDC.moq)) { eleArt.negativeRemStock_=(true); eleOrd }));
      eleArt
    }).filter(_.isNegativeRemStockExist)
  }

  def autoArticleExchange(filterEty: StockAssignSelectedEntity, masterList: ListBuffer[StockAssignArticleEntity], saADSGlue: StockAssignArtDcStGlue) = {

    val artExchangeGlue = new StockAssignmentExchangeArtSearchGlue()
    val artDcStGlue = new StockAssignArtDcStGlue()
    val noTidArt = ListBuffer[StockAssignExchangeArtEntity]()
    val liSAArt = new ListBuffer[StockAssignArticleEntity]()
    val listArticles = masterList.filter(ele => ele.wishQty > 0 && !ele.getChangeType().toString().equalsIgnoreCase("ADD") && !ele.isQuantityGapBalanced())
    val listArticlesZeroGap = masterList.filter(ele => ele.wishQty > 0 && !ele.getChangeType().toString().equalsIgnoreCase("ADD") && ele.isQuantityGapBalanced())
    log.info("listArticles Size"+listArticles.size)    
    log.info("listArticlesZeroGap size"+listArticlesZeroGap.size)
    
    //val filterEnty = getSelFilterEntity()
    val artExSearchTyp = RootApp.getArtExchangeSearchTyp(filterEty.puar) 
    
    listArticles.foreach(ele => {
      if(MoqPermap.get(filterEty.projektID).isDefined)
      ele.reqPerc__=(MoqPermap.get(filterEty.projektID).getOrElse(0))
      }) 
      

    listArticles.foreach(selExArtEnt => {
      log.info("inside autoexport article exchange selected article  " + selExArtEnt.avg)
      liSAArt.clear()
      artExSearchTyp._2 match {
        case RootAppConstants.ART_NO => autoArtNoRes_=(selExArtEnt.artNo.toString)
        case RootAppConstants.SG =>
          if (selExArtEnt.sortgroup == 0) autoSGNoRes_=("0")
          else autoSGNoRes_=(selExArtEnt.sortgroup.toString)
        case RootAppConstants.NO => autoArtNo = true
        case _                   =>
      }

      if (autoArtNo == false && autoSGNoRes != "0") {
        var bbdArtList = artExchangeGlue.getBBDArtList(filterEty, autoSGNoRes, autoArtNoRes)
        bbdArtList = if(RootAppConstants.ART_NO==artExSearchTyp._2) bbdArtList.filter{x =>(selExArtEnt.bundleNo==x.gebiNr)} else bbdArtList
        bbdArtList = bbdArtList.filter(_.bbdQty >0)
        var availblestock = 0f
        if (bbdArtList.size > 0) {
      log.info("doArtExchForAll process is  started insdie BBD process.")
      if(selExArtEnt.assQty >0) {
          /* when bbd and bbd articles present for a given article then remove if any assignment from imports*/
          availblestock=selExArtEnt.assQty 
          selExArtEnt.assQty = 0
          performCalc4AutoExport(selExArtEnt, calcRoutine,false)
          }
      var gap =0f
      val targetArtList = artExchangeGlue.getBBDExchangeArticles(filterEty, autoArtNoRes, "", "", autoSGNoRes, "", true,true,bbdArtList)
      val selArtDCEntites = selExArtEnt.dcEntities
    
      if(availblestock>0f) {targetArtList.filter(e => (e.avg == selExArtEnt.avg)).foreach{ele=>ele.availableStock=ele.availableStock+availblestock}}
      
      val exchangeArtList = targetArtList./*filterNot(e => (e.avg == selExArtEnt.avg)).*/filter { lbart => lbart.availableStock > 0.00  }
      log.info("AutoExport BBD article exchange articles with ufmstock >0 size "+exchangeArtList.size)
      
      AutoArticleExchangeUtil.exchangeArtDCValidate(exchangeArtList, selArtDCEntites)
      
      AutoArticleExchangeUtil.exchangeArtDCStoreValidate(exchangeArtList, selArtDCEntites)
      var remainingGap = selExArtEnt.quantityGap.unary_-
      var balQty = 0f

     // geArtList.foreach { e=>println(e.avg+" :: "+e.dcEntity.dcNr)}
      val dclist=selArtDCEntites.filter { x => x.quantityGap<0 }.map(_.dcno)
      val qtyAllocatedArtMap = HashMap[(ArtVarGeb,Int),StockAssignExchangeArtEntity]()  
      
      log.info("doArtExchForAll AutoExport BBD Exchange art list size is." + exchangeArtList.size )
      exchangeArtList.foreach(ele => {
      if(MoqPermap.get(filterEty.projektID).isDefined)
      ele.reqPerc__=(MoqPermap.get(filterEty.projektID).getOrElse(0))
      log.info("Before moq percentage bbd qty for article" +ele.avg + " is " + ele.bbdQty)
      if(ele.reqPerc >0) ele.bbdQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.bbdQty, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
      else  ele.bbdQty = calcRoutine.getCeiled2MOQ(ele.bbdQty, ele.dcmoq, ele.dcMoqFactor)
                          
      log.info("after moq percentage bbd qty for article" +ele.avg + " is " + ele.bbdQty)
      })
      exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) }sortWith ((a, b) => a.bbdDate.before(b.bbdDate)) foreach(ele => {
        var canExcahnge = false
        val alreadyAllocatedQtyatDCLevel = qtyAllocatedArtMap.values.filter{ x => dclist.contains(x.dcEntity.dcNr) }.foldLeft(0f)(_ + _.allocatedStock)
        
       // ele.ufmStock = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.ufmStock, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
        ele.availableStock = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.availableStock, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
      
       
        /* we have to adjust the Dc level gap for already existing article when same avg is looping again */
        gap = selArtDCEntites.filter { x => x.dcno==ele.dcEntity.dcNr }.map(_.quantityGap.unary_-).head
        gap = gap - alreadyAllocatedQtyatDCLevel

             /*first check same avg and dc ele exists in the map ..if yes adjust the available stock/ DC gap  of the this element by removing already allocated stock of the existing ele*/
               if (qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))) {
              val existingEle = qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).get
             // ele.ufmStock = ele.ufmStock - existingEle.allocatedStock
              ele.availableStock = ele.availableStock - existingEle.allocatedStock
              if (gap >= ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= ele.availableStock) {
                  remainingGap = remainingGap - ele.availableStock
                  gap = gap - ele.ufmStock
                  ele.dist_Qty = ele.dist_Qty + ele.availableStock
                  ele.allocatedStock = ele.availableStock
                  ele.availableStock = ele.availableStock - ele.availableStock
                  ele.canExcahnge = true
                } else {
                  remainingGap = remainingGap - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.dist_Qty = ele.dist_Qty + ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  ele.allocatedStock = ele.bbdQty
                  ele.canExcahnge = true
                }
              } else if (gap < ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= gap) {
                  ele.allocatedStock = gap
                  remainingGap = remainingGap - gap
                  ele.availableStock = ele.availableStock - gap
                  ele.dist_Qty = ele.dist_Qty +gap
                  gap = gap - gap
                  ele.canExcahnge = true
                } else {
                  ele.allocatedStock = ele.bbdQty
                  remainingGap = remainingGap - ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.dist_Qty = ele.dist_Qty+ele.bbdQty
                  ele.canExcahnge = true
                }
              }
                                
                  /*Adjusting the final allocated stock  and availableStock of the existing element in the map */
              
              var tarQty = ele.allocatedStock
              val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(tarQty, ele.dcmoq, ele.dcMoqFactor, selExArtEnt.reqPerc)
              ele.allocatedStock =roundeTarQty
              existingEle.allocatedStock = existingEle.allocatedStock + ele.allocatedStock
              existingEle.availableStock = existingEle.availableStock - ele.allocatedStock

            } else {

              if (gap >= ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= ele.availableStock) {
                  remainingGap = remainingGap - ele.availableStock
                  gap = gap - ele.availableStock
                  ele.dist_Qty= ele.dist_Qty+ele.availableStock
                  ele.allocatedStock = ele.availableStock
                  ele.ufmStock = ele.availableStock - ele.availableStock                  
                  ele.canExcahnge = true
                  
                } else {
                  remainingGap = remainingGap - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.dist_Qty =  ele.dist_Qty+ele.bbdQty
                  ele.allocatedStock = ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  ele.canExcahnge = true
                  
                }
              } else if (gap < ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= gap) {
                  ele.allocatedStock = gap
                  remainingGap = remainingGap - gap
                  ele.dist_Qty = ele.dist_Qty + gap                  
                  ele.availableStock = ele.availableStock - gap 
                  gap = gap - gap
                  ele.canExcahnge = true
                  
                } else {
                  ele.allocatedStock = ele.bbdQty
                  remainingGap = remainingGap - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  ele.dist_Qty = ele.dist_Qty+ ele.bbdQty
                  ele.canExcahnge = true
                 
                }
              }
              
               
              var tarQty = ele.allocatedStock
              val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(tarQty, ele.dcmoq, ele.dcMoqFactor, selExArtEnt.reqPerc)
              ele.allocatedStock =roundeTarQty
              qtyAllocatedArtMap.+=((ele.avg, ele.dcEntity.dcNr) -> ele)
              
            }
      })
      if (gap > 0) {
              filterEty.artNo = selExArtEnt.artNo.toString()
              val targetArtList = artExchangeGlue.getExchangeArticles(filterEty, autoArtNoRes, "", "", autoSGNoRes, "", true)
              val selArtDCEntites = selExArtEnt.dcEntities
               if(availblestock>0f) {targetArtList.filter(e => (e.avg == selExArtEnt.avg)).foreach{ele=>ele.availableStock=ele.availableStock+availblestock}}
              val exchangeArtList = targetArtList./*filterNot(e => (e.avg == selExArtEnt.avg)).*/filter { lbart => lbart.availableStock > 0.00 }
              // articleSearchPanel.
              AutoArticleExchangeUtil.exchangeArtDCValidate(exchangeArtList, selArtDCEntites)
              //articleSearchPanel.
              AutoArticleExchangeUtil.exchangeArtDCStoreValidate(exchangeArtList, selArtDCEntites)
              val alreadyDistWithBBD = qtyAllocatedArtMap.values.foldLeft(0f)((a,ele)=> (ele.allocatedStock + a))
              log.info("In open orders dist : Already distributed from BBD process " + alreadyDistWithBBD )

              var remainingGap = selExArtEnt.quantityGap.unary_-
              remainingGap = remainingGap - alreadyDistWithBBD
              
              var balQty = 0f
              //      exchangeArtList.foreach { e=>println(e.avg+" :: "+e.dcEntity.dcNr)}
              val dclist = selArtDCEntites.filter { x => x.quantityGap < 0 }.map(_.dcno)
              var dclevelgap = HashMap[Int, Float]()
              var bbdQty = alreadyDistWithBBD
              
              val filteredExchangeList = exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) }
              val stocOrdList= filteredExchangeList.flatMap(_.artStockOrds).filter(ele => dclist.contains(ele.dcNr)) 
              var reqOrdList = stocOrdList.sortBy(_.delDate)
              var praticipatedARt: StockAssignExchangeArtEntity =null
              
              exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) } foreach (ele => {
                val alreadyPraticipatedINBBDArt = qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))
                if (alreadyPraticipatedINBBDArt) {
                  //praticipatedARt = qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).get
                  qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).foreach { value => praticipatedARt = value}
                  log.info("Already praticipated in BBD artlist process so removing already allocated stock in avaliable stock of the article :avalibale stokc-->" + ele.availableStock + "praticipatedARt.allocatedStock -->" + praticipatedARt.allocatedStock)
                  
                  ele.availableStock = ele.availableStock - praticipatedARt.allocatedStock
                  //ele.allocatedStock = praticipatedARt.allocatedStock
                }
              })
              
              reqOrdList.foreach(elem=>{
               log.info("stockrder remaining qunatity"+elem.remStock())
               var remQty=elem.remStock()
               val exchangeArtListInfo = exchangeArtList.filter(_.avg==elem.avg)
               if(elem.remStock()>0){
                 exchangeArtListInfo.foreach(ele=>{
                 log.info("article : "+ele.art_no+"allocatated stock :"+ele.allocatedStock)
                val alreadyPraticipatedINBBDArt = qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))
                val dcCheck=if(ele.dcEntity.dcNr==elem.dcNr) true else false
                var distQtyallocated = 0f
               /* if(alreadyPraticipatedINBBDArt){
                 if(bbdQty>=elem.remStock()){
                   bbdQty=bbdQty-elem.remStock()
                 }
                 else if(bbdQty<elem.remStock()){
                   remQty=elem.remStock() -bbdQty
                   bbdQty=0
                 }
                } else remQty = elem.remStock()
                if(remQty!=0){*/
               
                if (ele.availableStock > 0 && remainingGap > 0 && dcCheck) {
                  var canExcahnge = false
                  var gap = selArtDCEntites.filter { x => x.dcno == ele.dcEntity.dcNr }.map(_.quantityGap.unary_-).head
                 gap = gap - alreadyDistWithBBD

                  /*ufm 871 changes  dc gap already allocated is removing from the dc gap*/
                  var alreadyAllocatedDcGap = 0f

                  if (dclevelgap.contains(ele.dcEntity.dcNr)) alreadyAllocatedDcGap = dclevelgap.get(ele.dcEntity.dcNr).get
                  gap = gap - alreadyAllocatedDcGap

                  if (gap >= ele.availableStock && gap != 0 && remainingGap > 0 && gap >= remQty) {
                    remainingGap = remainingGap - remQty
                    ele.availableStock = ele.availableStock - remQty
                    ele.allocatedStock = ele.allocatedStock+ remQty
                    distQtyallocated = remQty
                    elem.distQty = elem.distQty + remQty
                    gap=gap-remQty
                    ele.canExcahnge = true
                  } else if (gap < ele.availableStock && gap != 0 && remainingGap > 0 && gap <= remQty) {
                    ele.availableStock = ele.availableStock - gap
                    ele.allocatedStock = ele.allocatedStock + gap
                    remainingGap = remainingGap - gap
                    elem.distQty =elem.distQty+ gap
                    distQtyallocated = gap
                    gap=gap-gap
                    ele.canExcahnge = true
                  }
                  else if (gap < ele.availableStock && gap != 0 && remainingGap > 0 && gap >= remQty) {
                    remainingGap = remainingGap - remQty
                    ele.availableStock = ele.availableStock - remQty
                    ele.allocatedStock = ele.allocatedStock+ remQty
                    distQtyallocated = remQty
                    elem.distQty = elem.distQty + remQty
                    gap=gap-remQty
                    ele.canExcahnge = true
                  }
                   //ele.canExcahnge = canExcahnge
                  if (!dclevelgap.contains(ele.dcEntity.dcNr)) { dclevelgap += (ele.dcEntity.dcNr -> ele.allocatedStock ) }
                        else {
                          val dcGap = dclevelgap.get(ele.dcEntity.dcNr).get
                          dclevelgap.+=(ele.dcEntity.dcNr -> (dcGap + distQtyallocated))
                        }
                   }
                //}
                  })
                }
              })
                  
                  exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) } foreach(ele=>{
               log.info("Article : "+ele.art_no+" allocated stock before: "+ele.allocatedStock+"participated allocatedstock before : "+praticipatedARt.allocatedStock )
              val alreadyPraticipatedINBBDArt = qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))  
              //praticipatedARt = qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).get
              qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).foreach { value => praticipatedARt = value}
              val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.allocatedStock, ele.dcmoq, ele.dcMoqFactor, selExArtEnt.reqPerc)
                  ele.allocatedStock =roundeTarQty
                  if(alreadyPraticipatedINBBDArt && ele.canExcahnge) praticipatedARt.allocatedStock = praticipatedARt.allocatedStock + ele.allocatedStock
                  else if(ele.canExcahnge) qtyAllocatedArtMap.+=((ele.avg, ele.dcEntity.dcNr) -> ele)
                  log.info("art_number"+ele.art_no+"allocated stock : "+ele.allocatedStock+"participated allocatedstock : "+praticipatedARt.allocatedStock )
              }) 
            }
                  
                  
                 
                
      
      
      qtyAllocatedArtMap.values.foreach(ele => {
        if (ele.canExcahnge) {
          val artNo = ele.art_no.toString()
          val exNTSAArt = ListBuffer().++=(artDcStGlue.getArtDcStList(filterEty, null, artNo,true,true).values)
          if (exNTSAArt.filter(_.avg == ele.avg).size == 0) noTidArt += ele
          val exSAArticles = ListBuffer().++=(artDcStGlue.getExchangeArtDcStList(noTidArt.toList, filterEty,true,true).values)
          val finalList = (exNTSAArt).++=(exSAArticles)
           val targetList = if(RootAppConstants.ART_NO==artExSearchTyp._2) finalList.filter{x =>(selExArtEnt.bundleNo==x.bundleNo &&selExArtEnt.bundleNo==ele.gebi_nr)}
           else finalList
           if(targetList.isEmpty &&ele.allocatedStock>0 )remainingGap=remainingGap + ele.allocatedStock
            targetList.foreach(saArticle => {
              if (ele.avg == saArticle.avg) {
                saArticle.dcEntities.foreach(saDc => {
                  if (saDc.dcno == ele.dcEntity.dcNr) {
                  var remQty = if(ele.avg==selExArtEnt.avg) ele.allocatedStock+ele.availableStock else saDc.getDCRemStock(saDc.orderList.toList)
                  remQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(remQty, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
       
                  if(remQty==0 || (remQty < ele.allocatedStock)) log.error("Remaining qty exists. Consider stock from future orders for exchange ! For Article AVG:" + saArticle.avg)
                  
                    //var tarQty = balQty + ele.allocatedStock here we are not adding bal qty of any thing is missing 
                  var tarQty = ele.allocatedStock
                    if (remQty >= tarQty) {
                      saDc.exDCAllocate_=(tarQty)
                      balQty = 0f 
                    } else if (remQty < tarQty) {
                       log.info("before remaining qty before rounding  " +ele.avg + " is " + remQty)
                       /*val adjustedRemQty = if(ele.reqPerc >0) UFMUtils.roundQtyToMoqBasedonPerc(remQty, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
                       else calcRoutine.getCeiled2MOQ(remQty, ele.dcmoq, ele.dcMoqFactor)
                      */
                      val adjustedRemQty = calcRoutine.getCeiled2MOQ(remQty, ele.dcmoq, ele.dcMoqFactor)
                      log.info("after remaining qty before rounding" +ele.avg + " is " + adjustedRemQty)
     
                      saDc.exDCAllocate_=(adjustedRemQty)
                      balQty = tarQty - adjustedRemQty
                    }
                  }
                })
              }
            })
          targetList.foreach(ele => {
            var blnExDCAllocate = false
            ele.dcEntities.foreach(deEle => {
              if (deEle.exDCAllocate > 0) blnExDCAllocate = true
            })
            if (blnExDCAllocate) liSAArt.append(ele)
          })
        } // end of if condition
      })
     if (liSAArt.size > 0) { 
     liSAArt.toList.foreach(ele => ele.evaluateCalcFields())
          val res = AutoArticleExchangeUtil.addExcahngeArticles(liSAArt, masterList, selExArtEnt, filterEty.puar,true,isFromAutoExport=true)
          val liArts = new ListBuffer[StockAssignArticleEntity]()
          res._2.foreach { x => if (x.changeType == StateChangeType.UPDATE || x.changeType == StateChangeType.ADD) liArts.+=(x) }
          if(!liArts.contains(selExArtEnt)) liArts.+=(selExArtEnt)
          liArts.filter { ele => ele.avg== selExArtEnt.avg} foreach{ele=>
          if(ele.wishQty!=ele.assQty && ele.remQty>=ele.assQty) {
          ele.assQty_=(ele.wishQty) 
          performCalc4AutoExport(ele, calcRoutine,false) } }   
      
     if (liArts.size > 0) {
            saADSGlue.doSync(liArts, filterEty)
            saADSGlue.updateBBDDistQty(exchangeArtList, "AUTOEXPORT")
          }  
       }
     else log.info("No articles found to exchange for selected article: "+selExArtEnt.avg)
    } else {

          val targetArtList = artExchangeGlue.getExchangeArticles(filterEty, autoArtNoRes, "", "", autoSGNoRes, "")
          val selArtDCEntites = selExArtEnt.dcEntities
          val exchangeArtList = targetArtList.filterNot(e => (e.avg == selExArtEnt.avg)).filter { lbart => lbart.availableStock > 0.00 }
          AutoArticleExchangeUtil.exchangeArtDCValidate(exchangeArtList, selArtDCEntites)
          AutoArticleExchangeUtil.exchangeArtDCStoreValidate(exchangeArtList, selArtDCEntites)
          

          var remainingGap = selExArtEnt.quantityGap.unary_-
          var balQty = 0f
          val dclist = selArtDCEntites.filter { x => x.quantityGap < 0 }.map(_.dcno)
          var dclevelgap = HashMap[Int, Float]()
          exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) } sortBy (_.availableStock) foreach (ele => {
            var canExcahnge = false
            var gap = selArtDCEntites.filter { x => x.dcno == ele.dcEntity.dcNr }.map(_.quantityGap.unary_-).head
            
             /*ufm 871 changes  dc gap already allocated is removing from the dc gap*/
            var alreadyAllocatedDcGap = 0f
        
             if(dclevelgap.contains(ele.dcEntity.dcNr)) alreadyAllocatedDcGap = dclevelgap.get(ele.dcEntity.dcNr).get
             gap = gap - alreadyAllocatedDcGap  
            if (gap >= ele.availableStock && gap != 0 && remainingGap > 0) {
              remainingGap = remainingGap - ele.availableStock
              ele.allocatedStock = ele.availableStock
              canExcahnge = true
            } else if (gap < ele.availableStock && gap != 0 && remainingGap > 0) {
              ele.allocatedStock = gap
              remainingGap = remainingGap - gap
              canExcahnge = true
            }
            if (canExcahnge) {
              val artNo = ele.art_no.toString()
              val exNTSAArt = ListBuffer().++=(artDcStGlue.getArtDcStList(filterEty, null, artNo, true).values)
              if (exNTSAArt.filter(_.avg == ele.avg).size == 0) noTidArt += ele
              val exSAArticles = ListBuffer().++=(artDcStGlue.getExchangeArtDcStList(noTidArt.toList, filterEty).values)
              val finalList = (exNTSAArt).++=(exSAArticles)
              val targetList = if (RootAppConstants.ART_NO == artExSearchTyp._2) finalList.filter { x => (selExArtEnt.bundleNo == x.bundleNo && selExArtEnt.bundleNo == ele.gebi_nr) }
              else finalList
              if (targetList.isEmpty && ele.allocatedStock > 0) remainingGap = remainingGap + ele.allocatedStock
              targetList.foreach(saArticle => {
                if (ele.avg == saArticle.avg) {
                  saArticle.dcEntities.foreach(saDc => {
                    if (saDc.dcno == ele.dcEntity.dcNr) {
                      val remQty = saDc.getDCRemStock(saDc.orderList.toList)
                      if (remQty == 0 || (remQty < ele.allocatedStock)) log.error("Remaining qty exists. Consider stock from future orders for exchange ! For Article AVG:" + saArticle.avg)
                      //                  log.info("target art:"+saArticle.avg+" exch art:"+ele.avg+" remqty:"+remQty +" allocatedStock:"+ele.allocatedStock)

                      var tarQty = balQty + ele.allocatedStock
                      if (remQty >= tarQty) {
                    val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPerc(tarQty, saDc.moq, saDc.orderFactor, selExArtEnt.reqPerc)
                      saDc.exDCAllocate_=(roundeTarQty)
                        if (!dclevelgap.contains(ele.dcEntity.dcNr)) { dclevelgap += (ele.dcEntity.dcNr -> roundeTarQty ) }
                        else {
                          val dcGap = dclevelgap.get(ele.dcEntity.dcNr).get
                          dclevelgap.+=(ele.dcEntity.dcNr -> (dcGap+roundeTarQty))
                        }
                      balQty = 0f
                    } else if (remQty < tarQty) {
                      val roundedRemQty = UFMUtils.roundQtyToMoqBasedonPerc(remQty, saDc.moq, saDc.orderFactor, saArticle.reqPerc)                   
                      saDc.exDCAllocate_=(roundedRemQty)
                      if (!dclevelgap.contains(ele.dcEntity.dcNr)) { dclevelgap += (ele.dcEntity.dcNr -> roundedRemQty ) }
                        else {
                          val dcGap = dclevelgap.get(ele.dcEntity.dcNr).get
                          dclevelgap.+=(ele.dcEntity.dcNr -> (dcGap+roundedRemQty))
                        }
                      balQty = tarQty - remQty
                    }
                    }
                  })
                }
              })
              targetList.foreach(ele => {
                var blnExDCAllocate = false
                ele.dcEntities.foreach(deEle => {
                  if (deEle.exDCAllocate > 0) blnExDCAllocate = true
                })
                if (blnExDCAllocate) liSAArt.append(ele)
              })
            } // end of if condition
          })
          if(liSAArt.size>0) {
          liSAArt.toList.foreach(ele => ele.evaluateCalcFields())
          val res = AutoArticleExchangeUtil.addExcahngeArticles(liSAArt, masterList, selExArtEnt, filterEty.puar,true)
          val liArts = new ListBuffer[StockAssignArticleEntity]()
          res._2.foreach { x => if (x.changeType == StateChangeType.UPDATE || x.changeType == StateChangeType.ADD) liArts.+=(x) }
          if (liArts.size > 0) saADSGlue.doSync(liArts, filterEty)
          else log.info("No article available for this article for exchange:" + selExArtEnt.avg)
        }
        }
      }
    })
    
    
    if(RootApp.considerZeroGapBBD.equalsIgnoreCase("J")){
    
    listArticlesZeroGap.foreach(ele => {
      if(MoqPermap.get(filterEty.projektID).isDefined)
      ele.reqPerc__=(MoqPermap.get(filterEty.projektID).getOrElse(0))
      })
      
      
     listArticlesZeroGap.foreach(selExArtEnt => {
      log.info("inside autoexport article exchange selected article for gap Zero " + selExArtEnt.avg)
      liSAArt.clear()
      artExSearchTyp._2 match {
        case RootAppConstants.ART_NO => autoArtNoRes_=(selExArtEnt.artNo.toString)
        case RootAppConstants.SG =>
          if (selExArtEnt.sortgroup == 0) autoSGNoRes_=("0")
          else autoSGNoRes_=(selExArtEnt.sortgroup.toString)
        case RootAppConstants.NO => autoArtNo = true
        case _                   =>
      }

      if (autoArtNo == false && autoSGNoRes != "0") {
        var bbdArtList = artExchangeGlue.getBBDArtList(filterEty, autoSGNoRes, autoArtNoRes)
        bbdArtList = if(RootAppConstants.ART_NO==artExSearchTyp._2) bbdArtList.filter{x =>(selExArtEnt.bundleNo==x.gebiNr)} else bbdArtList
        bbdArtList = bbdArtList.filter(_.bbdQty >0)
        var availblestock = 0f
        if (bbdArtList.size > 0) {
      log.info("doArtExchForAll process is  started insdie BBD process for gap Zero.")
      if(selExArtEnt.assQty >0) {
          /* when bbd and bbd articles present for a given article then remove if any assignment from imports*/
          availblestock=selExArtEnt.assQty
          selExArtEnt.assQty = 0
          performCalc4AutoExport(selExArtEnt, calcRoutine,false)
          }
      var gap =0f
      val targetArtList = artExchangeGlue.getBBDExchangeArticles(filterEty, autoArtNoRes, "", "", autoSGNoRes, "", true,true,bbdArtList)
      val selArtDCEntites = selExArtEnt.dcEntities
    
      if(availblestock>0f) {targetArtList.filter(e => (e.avg == selExArtEnt.avg)).foreach{ele=>ele.availableStock=ele.availableStock+availblestock}}
      
      val exchangeArtList = targetArtList./*filterNot(e => (e.avg == selExArtEnt.avg)).*/filter { lbart => lbart.availableStock > 0.00  }
      log.info("AutoExport BBD article exchange articles for gap Zero with ufmstock >0 size "+exchangeArtList.size)
      
      AutoArticleExchangeUtil.exchangeArtDCValidate(exchangeArtList, selArtDCEntites)
      
      AutoArticleExchangeUtil.exchangeArtDCStoreValidate(exchangeArtList, selArtDCEntites)
      var remainingGap = selExArtEnt.quantityGap.unary_-
      var balQty = 0f

     // geArtList.foreach { e=>println(e.avg+" :: "+e.dcEntity.dcNr)}
      val dclist=selArtDCEntites.filter { x => x.quantityGap<0 }.map(_.dcno)
      val qtyAllocatedArtMap = HashMap[(ArtVarGeb,Int),StockAssignExchangeArtEntity]()  
      
      log.info("doArtExchForAll AutoExport BBD Exchange art list size is." + exchangeArtList.size )
      exchangeArtList.foreach(ele => {
      if(MoqPermap.get(filterEty.projektID).isDefined)
      ele.reqPerc__=(MoqPermap.get(filterEty.projektID).getOrElse(0))
      log.info("Before moq percentage bbd qty for article" +ele.avg + " is " + ele.bbdQty)
      if(ele.reqPerc >0) ele.bbdQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.bbdQty, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
      else  ele.bbdQty = calcRoutine.getCeiled2MOQ(ele.bbdQty, ele.dcmoq, ele.dcMoqFactor)
                          
      log.info("after moq percentage bbd qty for article" +ele.avg + " is " + ele.bbdQty)
      })
      var availblesourceStock = 0f
      exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) }sortWith ((a, b) => a.bbdDate.before(b.bbdDate)) foreach(ele => {
        var canExcahnge = false
        val alreadyAllocatedQtyatDCLevel = qtyAllocatedArtMap.values.filter{ x => dclist.contains(x.dcEntity.dcNr) }.foldLeft(0f)(_ + _.allocatedStock)
        
       // ele.ufmStock = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.ufmStock, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
        ele.availableStock = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.availableStock, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
      
       
        /* we have to adjust the Dc level gap for already existing article when same avg is looping again */
        gap = selArtDCEntites.filter { x => x.dcno==ele.dcEntity.dcNr }.map(_.quantityGap.unary_-).head
        gap = gap - alreadyAllocatedQtyatDCLevel

             /*first check same avg and dc ele exists in the map ..if yes adjust the available stock/ DC gap  of the this element by removing already allocated stock of the existing ele*/
               if (qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))) {
              val existingEle = qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).get
             // ele.ufmStock = ele.ufmStock - existingEle.allocatedStock
              ele.availableStock = ele.availableStock - existingEle.allocatedStock
              if (gap >= ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= ele.availableStock) {
                  remainingGap = remainingGap - ele.availableStock
                  gap = gap - ele.ufmStock
                  ele.dist_Qty = ele.dist_Qty + ele.availableStock
                  ele.allocatedStock = ele.availableStock
                  ele.availableStock = ele.availableStock - ele.availableStock
                  ele.canExcahnge = true
                } else {
                  remainingGap = remainingGap - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.dist_Qty = ele.dist_Qty + ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  ele.allocatedStock = ele.bbdQty
                  ele.canExcahnge = true
                }
              } else if (gap < ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= gap) {
                  ele.allocatedStock = gap
                  remainingGap = remainingGap - gap
                  ele.availableStock = ele.availableStock - gap
                  ele.dist_Qty = ele.dist_Qty +gap
                  gap = gap - gap
                  ele.canExcahnge = true
                } else {
                  ele.allocatedStock = ele.bbdQty
                  remainingGap = remainingGap - ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.dist_Qty = ele.dist_Qty+ele.bbdQty
                  ele.canExcahnge = true
                }
              }
                                
                  /*Adjusting the final allocated stock  and availableStock of the existing element in the map */
              
              var tarQty = ele.allocatedStock
              val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(tarQty, ele.dcmoq, ele.dcMoqFactor, selExArtEnt.reqPerc)
              ele.allocatedStock =roundeTarQty
              existingEle.allocatedStock = existingEle.allocatedStock + ele.allocatedStock
              existingEle.availableStock = existingEle.availableStock - ele.allocatedStock

            } else {

              if (gap >= ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= ele.availableStock) {
                  remainingGap = remainingGap - ele.availableStock
                  gap = gap - ele.availableStock
                  ele.dist_Qty= ele.dist_Qty+ele.availableStock
                  ele.allocatedStock = ele.availableStock
                  ele.ufmStock = ele.availableStock - ele.availableStock                  
                  ele.canExcahnge = true
                  
                } else {
                  remainingGap = remainingGap - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.dist_Qty =  ele.dist_Qty+ele.bbdQty
                  ele.allocatedStock = ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  ele.canExcahnge = true
                  
                }
              } else if (gap < ele.availableStock && gap != 0 && remainingGap > 0) {
                if (ele.bbdQty >= gap) {
                  ele.allocatedStock = gap
                  remainingGap = remainingGap - gap
                  ele.dist_Qty = ele.dist_Qty + gap                  
                  ele.availableStock = ele.availableStock - gap 
                  gap = gap - gap
                  ele.canExcahnge = true
                  
                } else {
                  ele.allocatedStock = ele.bbdQty
                  remainingGap = remainingGap - ele.bbdQty
                  gap = gap - ele.bbdQty
                  ele.availableStock = ele.availableStock - ele.bbdQty
                  ele.dist_Qty = ele.dist_Qty+ ele.bbdQty
                  ele.canExcahnge = true
                 
                }
              }
              
               
              var tarQty = ele.allocatedStock
              val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(tarQty, ele.dcmoq, ele.dcMoqFactor, selExArtEnt.reqPerc)
              ele.allocatedStock =roundeTarQty
              qtyAllocatedArtMap.+=((ele.avg, ele.dcEntity.dcNr) -> ele)
              
            }
         if(ele.avg==selExArtEnt.avg) availblesourceStock = ele.availableStock
      })
      if (gap > 0) {
              filterEty.artNo = selExArtEnt.artNo.toString()
              val targetArtList = artExchangeGlue.getExchangeArticles(filterEty, autoArtNoRes, "", "", autoSGNoRes, "", true)
              val selArtDCEntites = selExArtEnt.dcEntities
               if(availblestock>0f) {targetArtList.filter(e => (e.avg == selExArtEnt.avg)).foreach{ele=>ele.availableStock=ele.availableStock+availblestock}}
              val exchangeArtList = targetArtList./*filterNot(e => (e.avg == selExArtEnt.avg)).*/filter { lbart => lbart.availableStock > 0.00 }
              // articleSearchPanel.
              AutoArticleExchangeUtil.exchangeArtDCValidate(exchangeArtList, selArtDCEntites)
              //articleSearchPanel.
              AutoArticleExchangeUtil.exchangeArtDCStoreValidate(exchangeArtList, selArtDCEntites)
              val alreadyDistWithBBD = qtyAllocatedArtMap.values.foldLeft(0f)((a,ele)=> (ele.allocatedStock + a))
              log.info("In open orders dist : Already distributed from BBD process " + alreadyDistWithBBD )

              var remainingGap = selExArtEnt.quantityGap.unary_-
              remainingGap = remainingGap - alreadyDistWithBBD
              
              var balQty = 0f
              //      exchangeArtList.foreach { e=>println(e.avg+" :: "+e.dcEntity.dcNr)}
              val dclist = selArtDCEntites.filter { x => x.quantityGap < 0 }.map(_.dcno)
              var dclevelgap = HashMap[Int, Float]()
              var bbdQty = alreadyDistWithBBD
              
              val filteredExchangeList = exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) }
              val stocOrdList= filteredExchangeList.flatMap(_.artStockOrds).filter(ele => dclist.contains(ele.dcNr)) 
              var reqOrdList = stocOrdList.sortBy(_.delDate)
              var praticipatedARt: StockAssignExchangeArtEntity =null
              
              exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) } foreach (ele => {
                val alreadyPraticipatedINBBDArt = qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))
                if (alreadyPraticipatedINBBDArt) {
                  //praticipatedARt = qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).get
                  qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).foreach { value => praticipatedARt = value}
                  log.info("Already praticipated in BBD artlist process so removing already allocated stock in avaliable stock of the article :avalibale stokc-->" + ele.availableStock + "praticipatedARt.allocatedStock -->" + praticipatedARt.allocatedStock)
                  
                  ele.availableStock = ele.availableStock - praticipatedARt.allocatedStock
                  //ele.allocatedStock = praticipatedARt.allocatedStock
                }
              })
              
              reqOrdList.foreach(elem=>{
               log.info("stockrder remaining qunatity"+elem.remStock())
               var remQty=elem.remStock()
               val exchangeArtListInfo = exchangeArtList.filter(_.avg==elem.avg)
               if(elem.remStock()>0){
                 exchangeArtListInfo.foreach(ele=>{
                 log.info("article : "+ele.art_no+"allocatated stock :"+ele.allocatedStock)
                val alreadyPraticipatedINBBDArt = qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))
                val dcCheck=if(ele.dcEntity.dcNr==elem.dcNr) true else false
                var distQtyallocated = 0f
               /* if(alreadyPraticipatedINBBDArt){
                 if(bbdQty>=elem.remStock()){
                   bbdQty=bbdQty-elem.remStock()
                 }
                 else if(bbdQty<elem.remStock()){
                   remQty=elem.remStock() -bbdQty
                   bbdQty=0
                 }
                } else remQty = elem.remStock()
                if(remQty!=0){*/
               
                if (ele.availableStock > 0 && remainingGap > 0 && dcCheck) {
                  var canExcahnge = false
                  var gap = selArtDCEntites.filter { x => x.dcno == ele.dcEntity.dcNr }.map(_.quantityGap.unary_-).head
                 gap = gap - alreadyDistWithBBD

                  /*ufm 871 changes  dc gap already allocated is removing from the dc gap*/
                  var alreadyAllocatedDcGap = 0f

                  if (dclevelgap.contains(ele.dcEntity.dcNr)) alreadyAllocatedDcGap = dclevelgap.get(ele.dcEntity.dcNr).get
                  gap = gap - alreadyAllocatedDcGap

                  if (gap >= ele.availableStock && gap != 0 && remainingGap > 0 && gap >= remQty) {
                    remainingGap = remainingGap - remQty
                    ele.availableStock = ele.availableStock - remQty
                    ele.allocatedStock = ele.allocatedStock+ remQty
                    distQtyallocated = remQty
                    elem.distQty = elem.distQty + remQty
                    gap=gap-remQty
                    ele.canExcahnge = true
                  } else if (gap < ele.availableStock && gap != 0 && remainingGap > 0 && gap <= remQty) {
                    ele.availableStock = ele.availableStock - gap
                    ele.allocatedStock = ele.allocatedStock + gap
                    remainingGap = remainingGap - gap
                    elem.distQty =elem.distQty+ gap
                    distQtyallocated = gap
                    gap=gap-gap
                    ele.canExcahnge = true
                  }
                  else if (gap < ele.availableStock && gap != 0 && remainingGap > 0 && gap >= remQty) {
                    remainingGap = remainingGap - remQty
                    ele.availableStock = ele.availableStock - remQty
                    ele.allocatedStock = ele.allocatedStock+ remQty
                    distQtyallocated = remQty
                    elem.distQty = elem.distQty + remQty
                    gap=gap-remQty
                    ele.canExcahnge = true
                  }
                   //ele.canExcahnge = canExcahnge
                  if (!dclevelgap.contains(ele.dcEntity.dcNr)) { dclevelgap += (ele.dcEntity.dcNr -> ele.allocatedStock ) }
                        else {
                          val dcGap = dclevelgap.get(ele.dcEntity.dcNr).get
                          dclevelgap.+=(ele.dcEntity.dcNr -> (dcGap + distQtyallocated))
                        }
                   }
                //}
                  })
                }
              })
                  
                  exchangeArtList.filter { x => dclist.contains(x.dcEntity.dcNr) } foreach(ele=>{
               log.info("Article : "+ele.art_no+" allocated stock before: "+ele.allocatedStock+"participated allocatedstock before : "+praticipatedARt.allocatedStock )
              val alreadyPraticipatedINBBDArt = qtyAllocatedArtMap.contains((ele.avg, ele.dcEntity.dcNr))  
              //praticipatedARt = qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).get
              qtyAllocatedArtMap.get((ele.avg, ele.dcEntity.dcNr)).foreach { value => praticipatedARt = value}
              val roundeTarQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(ele.allocatedStock, ele.dcmoq, ele.dcMoqFactor, selExArtEnt.reqPerc)
                  ele.allocatedStock =roundeTarQty
                  if(alreadyPraticipatedINBBDArt && ele.canExcahnge) praticipatedARt.allocatedStock = praticipatedARt.allocatedStock + ele.allocatedStock
                  else if(ele.canExcahnge) qtyAllocatedArtMap.+=((ele.avg, ele.dcEntity.dcNr) -> ele)
                  log.info("art_number"+ele.art_no+"allocated stock : "+ele.allocatedStock+"participated allocatedstock : "+praticipatedARt.allocatedStock )
              }) 
            }
      
      val temp111 = qtyAllocatedArtMap
      qtyAllocatedArtMap.values.foreach(ele => {
        if (ele.canExcahnge) {
          val artNo = ele.art_no.toString()
          val exNTSAArt = ListBuffer().++=(artDcStGlue.getArtDcStList(filterEty, null, artNo,true,true).values)
          if (exNTSAArt.filter(_.avg == ele.avg).size == 0) noTidArt += ele
          val exSAArticles = ListBuffer().++=(artDcStGlue.getExchangeArtDcStList(noTidArt.toList, filterEty,true,true).values)
          val finalList = (exNTSAArt).++=(exSAArticles)
           val targetList = if(RootAppConstants.ART_NO==artExSearchTyp._2) finalList.filter{x =>(selExArtEnt.bundleNo==x.bundleNo &&selExArtEnt.bundleNo==ele.gebi_nr)}
           else finalList
           if(targetList.isEmpty &&ele.allocatedStock>0 )remainingGap=remainingGap + ele.allocatedStock
            targetList.foreach(saArticle => {
              if (ele.avg == saArticle.avg) {
                saArticle.dcEntities.foreach(saDc => {
                  if (saDc.dcno == ele.dcEntity.dcNr) {
                  var remQty = if(ele.avg==selExArtEnt.avg) ele.allocatedStock+ele.availableStock else saDc.getDCRemStock(saDc.orderList.toList)
                  remQty = UFMUtils.roundQtyToMoqBasedonPercForBBD(remQty, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
       
                  if(remQty==0 || (remQty < ele.allocatedStock)) log.error("Remaining qty exists. Consider stock from future orders for exchange ! For Article AVG:" + saArticle.avg)
                  
                    //var tarQty = balQty + ele.allocatedStock here we are not adding bal qty of any thing is missing 
                  var tarQty = ele.allocatedStock
                    if (remQty >= tarQty) {
                      saDc.exDCAllocate_=(tarQty)
                      balQty = 0f 
                    } else if (remQty < tarQty) {
                       log.info("before remaining qty before rounding  " +ele.avg + " is " + remQty)
                       /*val adjustedRemQty = if(ele.reqPerc >0) UFMUtils.roundQtyToMoqBasedonPerc(remQty, ele.dcmoq, ele.dcMoqFactor, ele.reqPerc)
                       else calcRoutine.getCeiled2MOQ(remQty, ele.dcmoq, ele.dcMoqFactor)
                      */
                      val adjustedRemQty = calcRoutine.getCeiled2MOQ(remQty, ele.dcmoq, ele.dcMoqFactor)
                      log.info("after remaining qty before rounding" +ele.avg + " is " + adjustedRemQty)
     
                      saDc.exDCAllocate_=(adjustedRemQty)
                      balQty = tarQty - adjustedRemQty
                    }
                  }
                })
              }
            })
          targetList.foreach(ele => {
            var blnExDCAllocate = false
            ele.dcEntities.foreach(deEle => {
              if (deEle.exDCAllocate > 0) blnExDCAllocate = true
            })
            if (blnExDCAllocate) liSAArt.append(ele)
          })
        } // end of if condition
      }) 
     if (liSAArt.size > 0) { 
     liSAArt.toList.foreach(ele => ele.evaluateCalcFields())
          val res = AutoArticleExchangeUtil.addExcahngeArticles(liSAArt, masterList, selExArtEnt, filterEty.puar,true,isFromAutoExport=true)
          val liArts = new ListBuffer[StockAssignArticleEntity]()
          res._2.foreach { x => if (x.changeType == StateChangeType.UPDATE || x.changeType == StateChangeType.ADD) liArts.+=(x) }
     val temp= !liArts.contains(selExArtEnt)
     if(!liArts.contains(selExArtEnt)) liArts.+=(selExArtEnt)
     liArts.filter { ele => ele.avg== selExArtEnt.avg} foreach{ele=>
       if(ele.wishQty!=ele.assQty && ele.remQty>=ele.assQty) {
       ele.assQty_=(ele.wishQty) 
       performCalc4AutoExport(ele, calcRoutine,false) } }   

     if (liArts.size > 0) {
            saADSGlue.doSync(liArts, filterEty)
            saADSGlue.updateBBDDistQty(exchangeArtList, "AUTOEXPORT")
          }  
       }
     else log.info("No articles found to exchange for selected article: "+selExArtEnt.avg)
    }
      }
    })
    }
  }

  
   val getEmailIDPuarLevelQry = """ select EMAIL_NAME from zb_eksg_xd where  eksg=? """
 
}