package net.metrosystems.ufm.ordermaintenance.stocord

import scala.annotation.serializable
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.ufm.ordermaintenance.stocord.comp.OMSOPanel
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.suppliercommunication.SCScreen
import net.metrosystems.base.util.DateUtil.{ getLogTime, getLogDuration }
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOArticleEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
import net.metrosystems.ufm.suppliercommunication.entity.SCGlue
import net.metrosystems.ufm.suppliercommunication.handlers.SCOperationHandlerExport
import java.util.Date
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.ufm.supplierassignment.SAScreen

/**
 * Util class which are executed for order type 'STOC'
 */
@serializable
class OMSOOperations(ms: OMScreen) {
  val panel = ms.soPnl
  val validate = panel.validate

  def doSave(target: AjaxRequestTarget, isFromExport: Boolean = false): Boolean = {
    printOrders(panel.ordList.filter(ord => (ord.getChangeType == StateChangeType.UPDATE || ord.articles.filter(_.hasStateChanged()).size > 0)))
    var isMsgShown = false
    var ordList = panel.ordList.filter(ord => (ord.getChangeType == StateChangeType.UPDATE || ord.articles.filter(_.hasStateChanged()).size > 0))
    if (!ordList.isEmpty) {
      validate.isValidForSave(ordList) match {
        case true => { printOrders(ordList); 
        var result:Int=0
        val list4NewStockOrders =panel.readGlue.saveStockOrder(ordList);
          if (list4NewStockOrders.size > 0) {
            synchronized {
              log.info(" the deleted article list" + ordList)
              panel.readGlue.doSync(ordList);
              doDelete(target, ordList)
              ms.showInfo("omsoArticleMove", target)
            }
            setFilterDeliveryDate(target)
          }
        else
        { 
        panel.readGlue.doSync(ordList);       
        }
        setFilterDeliveryDate(target) }
        case false => { isMsgShown = true; ms.showInfo("omAddArtZeroQtyMsg", target) }
      }
    }
    if (!isFromExport) doRefresh(target)
    isMsgShown  
    //    log.info("Start: OMSO artilce save clicked"); val startTime = getLogTime 
    //    var isMsgShown = false
    //    if (panel.canEditPriceOrdQty) {
    //      doQtyUpd(target)
    //    } else if (panel.canEditPriceOrdQty) {
    //      doPriceUpd(target)
    //    } else {
    //      var ordList = panel.ordList.filter(ord => ord.articles.filter(_.hasStateChanged()).size > 0)
    //      if (!ordList.isEmpty) {
    //        validate.isValidForSave(ordList) match {
    //          case true => { printOrders(ordList); panel.readGlue.doSync(ordList) }
    //          case false => { isMsgShown = true; ms.showInfo("omAddArtZeroQtyMsg", target) }
    //        }
    //      } 
    //    }
    //    log.info("End: OMSO artilce save clicked" + getLogDuration(startTime))      
    //    isMsgShown match {case false => doCallSuppCommunication(target); case true => /* Do nothing */}
  } //end of doSave

  def setFilterDeliveryDate(target: AjaxRequestTarget): Unit = {
    val oldDelDayFrom = panel.selFLEnty.get.delDayFrom
    val oldDelDayUntil = panel.selFLEnty.get.delDayUntil
    val newDelDayFrom = panel.ordList.groupBy(_.delDay).keySet.min
    val newDelDayUntil = panel.ordList.groupBy(_.delDay).keySet.max
    if (!(DateUtil.isSameDay(oldDelDayFrom, newDelDayFrom)) || (!DateUtil.isSameDay(oldDelDayUntil, newDelDayUntil))) {
      /**Setting new delivery dates in Filter entity*/
      panel.selFLEnty.get.delDayFrom_=(newDelDayFrom)
      panel.selFLEnty.get.delDayUntil_=(newDelDayUntil)

      ms.pageParameters.set("paramDelDayFrom", ms.rootSession.dateFormat format newDelDayFrom)
      ms.pageParameters.set("paramDelDayUntil", ms.rootSession.dateFormat format newDelDayUntil)
      var ordNos = ""
      panel.ordList.foreach(ord => { ordNos = ordNos + ord.ordNo + "," })
      if (ordNos.size > 0) {
        ordNos = ordNos.dropRight(1)
        ms.yellowPanel.vOrdNos_=(ordNos)
        ms.filterImg_=(true)
        ms.yellowPanel.modalpanel.filterEnty.ordNos_=(ordNos)
        target.add(ms.yellowPanel.modalpanel.ordNos)
        target.add(ms.yellowPanel.adlFilterImg)
        panel.selFLEnty.get.ordNos_=(ordNos)
      }
      /**Wrap the  delivery day*/
      ms.yellowPanel.vDeliveryDay_=((ms.rootSession.dateFormat format newDelDayFrom) + " - " + (ms.rootSession.dateFormat format newDelDayUntil))

      /**Setting new delivery dates in yellow panel*/
      target.add(ms.yellowPanel.delDayLink)
      /**Setting new delivery dates in Filter panel*/
      ms.yellowPanel.modalpanel.filterEnty.delDayFrom_=(newDelDayFrom); ms.yellowPanel.modalpanel.filterEnty.delDayUntil_=(newDelDayUntil)
      target.add(ms.yellowPanel.modalpanel.delDayFrom); target.add(ms.yellowPanel.modalpanel.delDayUntil)
    }

  }

  def doRefresh(target: AjaxRequestTarget): Unit = {
    log.info("Start: OMSO refresh clicked"); val startTime = getLogTime
    panel.ordList.clear();
    panel.ordList.appendAll(panel.getEntityData())
    panel.selectedOrd_=(if (panel.ordList.size > 0) panel.ordList.head else null)
    /* Select all check box is unselected */
    panel.isAllArtsSelected_=(false)
    target.add(panel.ordWmc)
    ms.soBtnPnl.enableResendStatus = if(panel.ordList.filter(_.isSelected).size > 0)true else false
    panel.populateChildRecords(target, Option(panel.ordList.head))
    panel.resetVariableStatus()
    ms.soBtnPnl.setButtonStatus("NONE");
    ms.soBtnPnl.setUpdateDelAddButtons(panel.selectedOrd)
    target.add(ms.soBtnPnl.wmc)
    log.info("End: OMSO refresh clicked" + getLogDuration(startTime))
  }

  def doDelete(target: AjaxRequestTarget, ordList: ListBuffer[OMSOOrderEntity]): Unit = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMSO delete clicked"); val startTime = getLogTime
    if (validate.isValidForDelete(panel.ordList)) {
      if (validate.canDoDelPriceQtyUpdateOnArticles(panel.ordList, target, STATUS_DEL)) {
        /* Remove the newly added articles, and populate the selected orders articles */
        panel.ordList.foreach(ordEnty => {
          ordEnty.articles_=(ordEnty.articles.filterNot(ele => ele.isSelected && ele.changeType == StateChangeType.ADD))
        })
        panel.populateChildRecords(target, Option(panel.selectedOrd))

        if (panel.setSelArtsStatus(StateChangeType.DELETE)) {
          ms.soBtnPnl.enableSaveStatus = true
          target.add(ms.soBtnPnl.wmc); target.add(panel.artWmc)
        }
          panel.readGlue.doUpdateNewStockOrder(ordList)
      }
    } else {
      ms.showInfo("omArtDelGRMsg", target)
    }
    log.info(s"${RootAppConstants.TRANS_END} End: OMSO delete clicked" + getLogDuration(startTime))
  } //end of doDelete

  def doClose(target: AjaxRequestTarget): Unit = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMSO close clicked"); val startTime = getLogTime
    if (validate.canCloseArticles(panel.ordList, target) && panel.setSelArtsStatus(StateChangeType.CLOSE)) {
      ms.soBtnPnl.enableSaveStatus_=(true)
      target.add(ms.soBtnPnl.wmc); target.add(panel.artWmc)
    } //end of close checks
    log.info(s"${RootAppConstants.TRANS_END} End: OMSO close clicked" + getLogDuration(startTime))
  } //end of doClose

  def doQtyUpd(target: AjaxRequestTarget): Unit = {
    log.info("Start: OMSO qty update clicked"); val startTime = getLogTime
    var ordList = panel.ordList.filter(ord => ord.articles.filter(_.getChangeType == StateChangeType.UPDATE).size > 0);
    printOrders(ordList)
    if (!ordList.isEmpty && validate.canDoDelPriceQtyUpdateOnArticles(panel.ordList,target, STATUS_QU_UPD)) {
      panel.readGlue.doQtyUpd(ordList)
    }
    log.info("End: OMSO qty update clicked" + getLogDuration(startTime))
  } //end of doQtyUpd

  def doPriceUpd(target: AjaxRequestTarget): Unit = {
    log.info("Start: OMSO price update clicked"); val startTime = getLogTime
    var ordList = panel.ordList.filter(ord => ord.articles.filter(_.getChangeType == StateChangeType.UPDATE).size > 0);
    printOrders(ordList)
    if (!ordList.isEmpty && validate.canDoDelPriceQtyUpdateOnArticles(panel.ordList, target, STATUS_PR_UPD)) {
      panel.readGlue.doPriceUpd(ordList)
    }
    log.info("End: OMSO price update clicked" + getLogDuration(startTime))
  } //end of doPriceUpd

  def doExport(target: AjaxRequestTarget): Unit = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMSO export clicked"); val startTime = getLogTime
    (doSave(target, true)) match {
      case false => doCallSuppCommunication(target)
      case true => /* Do nothing */
    }

    log.info(s"${RootAppConstants.TRANS_END} End: OMSO close clicked" + getLogDuration(startTime))
  } //end of doExport

  def doResend(target: AjaxRequestTarget): Unit = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMSO Resend clicked"); val startTime = getLogTime
     val selOrds =  panel.ordList.filter(_.isSelected)
    if(selOrds.size > 0) { 
     log.debug("No. of Orders are eligible for resend" +  panel.getEntityData().filter(_.isSelected).size)
    callSupplierComm(selOrds, RootAppConstants.UPDATE_MODE_PRICE_QUANTITY, true,false,false)
   }else ms.showErrorMsg(ms.getKeyVal("ReqAtLeastOneOrder") ,target) 
    
    log.info(s"${RootAppConstants.TRANS_END} End: OMSO Resend clicked" + getLogDuration(startTime))
  } //end of doResend
  
  /* UFM-789 To Notify for supplier communication  */
   def doNotiyOrds(target: AjaxRequestTarget): Unit = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} Start: OMSO Resend clicked"); val startTime = getLogTime
    doSave(target,true)
    val dbOrdList = panel.getEntityData()
    val notifiedOrds =  dbOrdList.filter { ord => {ord.ordStatus.equalsIgnoreCase(STATUS_NOTIFIED) && ord._articles.filter{ele => ele.artStatus.equalsIgnoreCase(STATUS_NOTIFY) || ele.artStatus.equalsIgnoreCase(STATUS_NOTIFY_ADD) || ele.artStatus.equalsIgnoreCase(STATUS_NOTIFY_DEL) }.length > 0}} 
    if(notifiedOrds.size > 0) { 
    callSupplierCommForNotifiedOrds(notifiedOrds, RootAppConstants.NOTIFY_MODE,true,false)
   }else ms.showErrorMsg(ms.getKeyVal("ReqAtLeastOneOrder") ,target) 
  } //end of doNotifyOrds
  
  
   /**
   *  Show STAS screen
   */

  def doShowSTASScreen(target: AjaxRequestTarget) = {
    log.debug("STASScreen  from OMSO screen Clicked")
    val selFLEnty = panel.selFLEnty
    var submitPageParams: PageParameters = new PageParameters
    submitPageParams.set("paramPUAR", selFLEnty.get.puar)
    submitPageParams.set("asrt",selFLEnty.get.assortment)
    submitPageParams.set("artno",ms.rootPageParameters.get("artno"))
    submitPageParams.set("subsysno",ms.rootPageParameters.get("subsysno"))
    submitPageParams.set("pid", ms.rootPageParameters.get("pid"))
    submitPageParams.set("isFromfilter", true)    
    submitPageParams.set("dc", ms.rootPageParameters.get("paramDc"))
    submitPageParams.set("awq", ms.rootPageParameters.get("awq"))
    submitPageParams.set("swq", ms.rootPageParameters.get("swq"))
    submitPageParams.set("qg", ms.rootPageParameters.get("qg"))
    submitPageParams.set("cut", ms.rootPageParameters.get("cut"))
    submitPageParams.set("remstkcriteria", ms.rootPageParameters.get("remstkcriteria"))
    submitPageParams.set("isAutoExp", ms.rootPageParameters.get("isAutoExp"))
    submitPageParams.set("varMerchGrp", ms.rootPageParameters.get("varMerchGrp"))
    submitPageParams.set("artdesc", ms.rootPageParameters.get("artdesc"))
    submitPageParams.set("deldaydc", ms.rootPageParameters.get("deldaydc"))
    submitPageParams.set("od", ms.rootPageParameters.get("od"))
    submitPageParams.set("ddsid", ms.rootPageParameters.get("ddsid"))
    submitPageParams.set("pageNo",ms.rootPageParameters.get("pageNo"))
    
     //Open the STAS screen 
    log.info("Submit parameters for nagavation to STOCK ASsignment screen  from OMSO " + submitPageParams)
    ms.setResponsePage(classOf[StockAssignmentScreen], ms.pageParameters.mergeWith(submitPageParams))
  }
  
  /**
   *  Show SA screen
   */

  def doShowSAScreen(target: AjaxRequestTarget) = {
    log.debug("Supplier Assignment Screen From OMSO screen clicked ")
    val selFLEnty = panel.selFLEnty
    var submitPageParams: PageParameters = new PageParameters
    submitPageParams.set("puar", selFLEnty.get.puar)
    submitPageParams.set("asrt", selFLEnty.get.assortment)
    submitPageParams.set("pid", ms.rootPageParameters.get("pid"))
    submitPageParams.set("dddc", ms.rootPageParameters.get("deldaydc"))
    submitPageParams.set("pageNo", ms.rootPageParameters.get("pageNo"))
    /* Open the SA screen */
    log.info("Submit parameters for nagavation to Suuplier Assignment screen  from OMSO " + submitPageParams)
    ms.setResponsePage(classOf[SAScreen], ms.pageParameters.mergeWith(submitPageParams))
  }

  def doCallSuppCommunication(target: AjaxRequestTarget, isResendOnly: Boolean = false): Unit = {
    if (validate.isSendUpdRequired(panel.ordList)) {

      log.debug("%%%%%%%%%%%%%%%%%%%%%%%%%% UI ORDERS %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%")
      printOrders(panel.ordList)
      val dbOrdList = panel.getEntityData()
      log.debug("%%%%%%%%%%%%%%%%%%%%%%%%%% DB ORDERS %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%")
      printOrders(dbOrdList)
      
     val selFLEnty = ms.getFilterEntity()
     if(!selFLEnty.get.isNotifiedOrders){
      val mode = validate.getUpdateMode(dbOrdList)
      log.debug("mode in callSupplierComm: " + mode)

      if (dbOrdList.size > 0 && !(mode.trim().equals(""))) {
        callSupplierComm(dbOrdList, mode, isResendOnly,false,false)
      } else {
        log.info("Either order list is empy or mode is empty, now we call the refresh insted of calling supplier communication.")
        doRefresh(target)
      }}
      /* UFM -789 send order  for Notified Orders */
     else {   
       val dbOrdList = panel.getEntityData() 
      val notifiedOrds = panel.ordList.filter { ele  => ele.isSelected && (ele.delDay.compareTo(new Date()) >= 0 || DateUtil.isSameDay(new Date(), ele.delDay))} 
      if(!notifiedOrds.isEmpty){
        notifiedOrds.foreach { selord => 
         dbOrdList.foreach { dbord => 
           if(selord.ordNo == dbord.ordNo)dbord.isSelected= selord.isSelected
           } 
      }}
      log.debug("%%%%%%%%%%%%%%%%%%%%%%%%%% DB ORDERS %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%")
      printOrders(dbOrdList)
      var mode = validate.getUpdateMode(dbOrdList)
      log.debug("mode in callSupplierComm: " + mode)
      if(((mode.trim().equals(""))) && dbOrdList.size > 0){mode =UPDATE_MODE_PRICE_QUANTITY 
      callSupplierComm(dbOrdList, mode, isResendOnly,true,false)
      }else {
        log.info("Either order list is empy or mode is empty, now we call the refresh insted of calling supplier communication.")
        doRefresh(target)
      }
      }
    } else doRefresh(target)
  }
  
  
  /**
   * /* UFM-789 To Notify for supplier communication  */
   * mode: Notify/Order
   */
  def callSupplierCommForNotifiedOrds(dbOrdList: ListBuffer[OMSOOrderEntity],mode: String,omStockOrderNotify:Boolean, confirmNotify:Boolean) = {
    log.debug("callSupplierComm from OMStockOrder on " + mode)

    var submitParameters: PageParameters = new PageParameters
    val selFLEnty = panel.selFLEnty
    val dtFmt = RootApp.dateFormat
    val tempDCLb = new ListBuffer[Long]
    val tempOrdLb = new ListBuffer[Long]
    val orders = new StringBuffer()

    val paramaView = ms.pageParameters.get("paramView")
    submitParameters.set("paramMode", mode)
    submitParameters.set("paramView",RootAppConstants.STOCK_ORDER_NEW)
    ms.pageParameters.set("paramView",RootAppConstants.STOCK_ORDER_NEW)
    submitParameters.set("paramOrdType", RootAppConstants.STOC_TYP)
    submitParameters.set("paramOmStcokOrdNotify", omStockOrderNotify)
    submitParameters.set("paramOmStcokOrdConfirmNotify", confirmNotify)
     ms.pageParameters.set("paramOmStcokOrdNotify", omStockOrderNotify)
     ms.pageParameters.set("paramOmStcokOrdConfirmNotify", confirmNotify)


    submitParameters.set("paramPuar",selFLEnty.get.puar)
    
    submitParameters.set("paramSlHierNo", RootApp.vl_HierLfd)
    submitParameters.set("paramSlNo", RootApp.vl)
    submitParameters.set("paramDcNo", selFLEnty.get.dcNo)

  
    if (selFLEnty.get.ordDay != null)
        submitParameters.set("paramOrdDate", dtFmt.format(selFLEnty.get.ordDay))
      else submitParameters.set("paramOrdDate", "EMPTY")
      
      if (selFLEnty.get.delDayFrom != null){
        submitParameters.set("paramdelDate", dtFmt.format(selFLEnty.get.delDayFrom))
        ms.pageParameters.set("paramdelDate", dtFmt.format(selFLEnty.get.delDayFrom))
      }
      else{ submitParameters.set("paramdelDate", "EMPTY"); ms.pageParameters.set("paramdelDate", "EMPTY")}
    
    if (selFLEnty.get.delDayUntil != null){
        submitParameters.set("paramDelDateUntil", dtFmt.format(selFLEnty.get.delDayUntil))
        ms.pageParameters.set("paramDelDateUntil", dtFmt.format(selFLEnty.get.delDayUntil))}
      else {submitParameters.set("paramDelDateUntil", "EMPTY"); ms.pageParameters.set("paramDelDateUntil",  "EMPTY")}

    
    dbOrdList.foreach(ordEle => {
        orders.append(ordEle.ordNo).append(",")
        if(ordEle.linkedOrdnrs.size > 0) orders.append(ordEle.linkedOrdnrs.mkString(",")).append(",")
      })

    if (orders != null && orders.length() > 0) {
      orders.deleteCharAt(orders.lastIndexOf(","))
    }
    submitParameters.set("paramOrdNoInCondition", orders.toString())
    ms.pageParameters.set("paramOrdNoInCondition", orders.toString())
    ms.pageParameters.set("paramMode", mode)
    ms.pageParameters.set("paramOrdType", submitParameters.get("paramOrdType"))

    log.info("Submit parameters for nagavation to supplier communication screen from OMSO " + submitParameters)
    ms.setResponsePage(classOf[SCScreen], submitParameters.mergeWith(ms.pageParameters))
  } //end of callSupplierComm

  /**
   * Send the updated orders to the supplier communication screen.
   * @params:  dbOrdList - List of orders from DB, mode: "UPDATE_MODE_PRICE"/"UPDATE_MODE_QUANTITY"/"UPDATE_MODE_OM"
   */
  def callSupplierComm(dbOrdList: ListBuffer[OMSOOrderEntity], mode: String, isResendOnly: Boolean = false, confirmNotify: Boolean, sendNotify:Boolean) = {

    if (dbOrdList.size > 0 && !(mode.trim().equals(""))) {
      log.debug("callSupplierComm from OMSO on " + mode)

      var submitParameters: PageParameters = new PageParameters
      val dtFmt = RootApp.dateFormat
      val orders = new StringBuffer()
      val stockOrdersList= new StringBuffer()
      val stockOrdersList4OMSO= new StringBuffer()
      val selFLEnty = panel.selFLEnty
      var ordEntLi = isResendOnly match {
        case true => dbOrdList.filter( ord => (ord.isSelected && filterSuppCommOrdsForResend(ord)))
        case false => dbOrdList.filter(filterSuppCommOrds(_))
      }
      submitParameters.set("paramResend", isResendOnly)
      val isDeliveryDateUpdate = validate.isDeliveryDateUpdate(dbOrdList)

      
      val stockOrders=dbOrdList.flatMap { ord => ord.articles.filter { ele=>ele.artStatus.equalsIgnoreCase("EXP")}}.map(_.newOrdNr).filter(ele=>ele>0)
      val stockOrders4OMSO=dbOrdList.filter { ord => ord.articles.filter { ele=>ele.artStatus.equalsIgnoreCase("EXP") && ele.suppNo>0 && ele.newOrdNr>0}.size>0}.map(_.ordNo).filter(ele=>ele>0)
      /* 
     * Prepare the orders for the multiple DC's.
     * If more than one dc exists set the dc parameter as blank
     * other wise set the dc number  as parameter.
     */

      submitParameters.set("paramMode", mode)
      submitParameters.set("paramView", RootAppConstants.ORDER_MAINTENANCE)
      submitParameters.set("paramOmStcokOrdConfirmNotify", confirmNotify)
      submitParameters.set("paramOmStcokOrdNotify", sendNotify)
      submitParameters.set("paramPuar", selFLEnty.get.puar)
      submitParameters.set("paramSlHierNo", RootApp.vl_HierLfd)
      submitParameters.set("paramSlNo", RootApp.vl)
      submitParameters.set("paramDcNo", selFLEnty.get.dcNo)
      if (selFLEnty.get.ordDay != null)
        submitParameters.set("paramOrdDate", dtFmt.format(selFLEnty.get.ordDay))
      else submitParameters.set("paramOrdDate", "EMPTY")

      if (selFLEnty.get.delDayFrom != null){
        submitParameters.set("paramdelDate", dtFmt.format(selFLEnty.get.delDayFrom))
        ms.pageParameters.set("paramdelDate", dtFmt.format(selFLEnty.get.delDayFrom))
      }
      else{ submitParameters.set("paramdelDate", "EMPTY"); ms.pageParameters.set("paramdelDate", "EMPTY")}

      if (selFLEnty.get.delDayUntil != null){
        submitParameters.set("paramDelDateUntil", dtFmt.format(selFLEnty.get.delDayUntil))
        ms.pageParameters.set("paramDelDateUntil", dtFmt.format(selFLEnty.get.delDayUntil))}
      else {submitParameters.set("paramDelDateUntil", "EMPTY"); ms.pageParameters.set("paramDelDateUntil",  "EMPTY")}

      //     if(selFLEnty.get.ordType != null && (mode == RootAppConstants.UPDATE_MODE_PRICE || mode == RootAppConstants.UPDATE_MODE_QUANTITY ))
      //       submitParameters.set("paramOrdType", RootAppConstants.PRE_TYP_UPDT)
      //     else if(selFLEnty.get.ordType != null && (mode == RootAppConstants.UPDATE_MODE_OM)) //mode == RootAppConstants.NOTIFY_MODE || mode == RootAppConstants.SEND_ORDER_MODE ||
      //    	submitParameters.set("paramOrdType", selFLEnty.get.ordType)
      //     else  submitParameters.set("paramOrdType", "EMPTY") 
      submitParameters.set("paramOrdType", RootAppConstants.PRE_TYP_UPDT)
      submitParameters.set("isDeliveryDateUpdate", isDeliveryDateUpdate)

      ordEntLi.foreach(ordEle => {
        orders.append(ordEle.ordNo).append(",")
        if(ordEle.linkedOrdnrs.size > 0) orders.append(ordEle.linkedOrdnrs.mkString(",")).append(",")
      })
           
      stockOrders.foreach(ordEle => {
        stockOrdersList.append(ordEle).append(",")
       
      })
      stockOrders4OMSO.foreach(ordEle => {
        stockOrdersList4OMSO.append(ordEle).append(",")
       
      })
         
      /* deleting last character "," from the 	orders StringBuffer */
      if (orders != null && orders.length() > 0) { orders.deleteCharAt(orders.lastIndexOf(",")) }
      submitParameters.set("paramOrdNoInCondition", orders.toString())
      
      ms.pageParameters.set("paramOrdNoInCondition", orders.toString())
      
      
       /* deleting last character "," from the 	orders StringBuffer */
      if (stockOrdersList != null && stockOrdersList.length() > 0) { stockOrdersList.deleteCharAt(stockOrdersList.lastIndexOf(",")) }
      submitParameters.set("paramOrdNoInCondition4Stock", stockOrdersList.toString())
      
      ms.pageParameters.set("paramOrdNoInCondition4Stock", stockOrdersList.toString())
      ms.pageParameters.set("paramOmStcokOrdConfirmNotify", confirmNotify)
      ms.pageParameters.set("paramOmStcokOrdNotify", sendNotify)
      
      
      
       /* deleting last character "," from the 	orders StringBuffer */
      if (stockOrdersList4OMSO != null && stockOrdersList4OMSO.length() > 0) { stockOrdersList4OMSO.deleteCharAt(stockOrdersList4OMSO.lastIndexOf(",")) }
      submitParameters.set("ordNoInCondition4StockSupEx", stockOrdersList4OMSO.toString())
      
      ms.pageParameters.set("ordNoInCondition4StockSupEx", stockOrdersList4OMSO.toString())
      
      
      ms.pageParameters.set("paramOrdType", submitParameters.get("paramOrdType"))
      ms.pageParameters.set("paramMode", mode)
      ms.pageParameters.set("paramResend", isResendOnly)

      log.info("Submit parameters for nagavation to supplier communication screen from OMSO " + submitParameters)
      ms.setResponsePage(classOf[SCScreen], submitParameters.mergeWith(ms.pageParameters))
    } //end of dbOrdList check.
  } //end of callSupplierComm
  
  /**
   * Prepare the required orders  for the supplier communication screen
   */
  def prepareOrders(ordEntLi: ListBuffer[OMSOOrderEntity], selFLEnty: Option[OMFilterEntity]): ListBuffer[String] = validate.prepareOrders(ordEntLi, selFLEnty)

  def filterSuppCommOrds(ordEnty: OMSOOrderEntity): Boolean = (ordEnty.articles.view.filter(art => panel.suppCommStatusLi.contains(art.artStatus)).size > 0 || ordEnty.ordStatus.equals(RootAppConstants.STATUS_DAT_UPD) || (ordEnty.isSelected && ordEnty.ordStatus.equals(RootAppConstants.STATUS_NOTIFIED)) )

  def filterSuppCommOrdsForResend(ordEnty: OMSOOrderEntity): Boolean = (ordEnty.articles.view.filter(art => panel.suppCommStatusLi.contains(art.artStatus)).size <= 0 && !(ordEnty.ordStatus.equals(RootAppConstants.STATUS_NOTIFIED) ||ordEnty.ordStatus.equals(RootAppConstants.STATUS_DAT_UPD))
   /* && !ordEnty.ordStatus.equals(RootAppConstants.STATUS_DEL)*/)

  val getUpdateMode = (artEnty: OMSOArticleEntity) => {
    (artEnty.getChangeType == StateChangeType.UPDATE) match {
      case true => if (artEnty.isOnlyPriceUpdated) "PR_UPD" else if (artEnty.isOnlyOrdQtyUpdated) ": QU_UPD" else if (artEnty.isPrQtyUpdated) ": PR_QU_UPD" else ": ***"
      case _ => "" /* Do nothing */
    }
  }

  /**
   * To print the existing orders.
   */
  def printOrders(ordLi: ListBuffer[OMSOOrderEntity]) = {
    ordLi.foreach(ord => {
      log.debug("************ Ord No: " + ord.ordNo + " ***************************")
      ord.articles.foreach(artEnty => {
        log.debug("    art no:" + artEnty.avg + " --> " + artEnty.changeType + getUpdateMode(artEnty))
      })
      log.debug("                                                               ")
    })
  }

}//end class