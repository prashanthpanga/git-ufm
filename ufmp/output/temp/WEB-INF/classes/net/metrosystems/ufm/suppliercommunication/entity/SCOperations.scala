package net.metrosystems.ufm.suppliercommunication.entity

import net.metrosystems.base.web.{ RootAppConstants, RootApp }
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.math.BigDecimal.int2bigDecimal
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.suppliercommunication.SCScreen
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.dsd.DSDOrdScreen
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.supplierassignment.SAScreen
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.ufm.stockassignment.entity.StockAssignParamEntity
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.stockassignment.entity.StockAssignSelectedEntity
import java.text.SimpleDateFormat
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.supplierassignment.entity.SAExportEntity
import java.util.Date
import net.metrosystems.ufm.suppliercommunication.handlers.SCOperationHandlerExport

@serializable
class SCOperations(ms: SCScreen) {

  /**
   * To respond to the button panel save button action
   */

  def doSave(target: AjaxRequestTarget): Unit = {
    try {
      if (isSuppListEmpty) {
        if (ms.scPanel._masterList.filter(_.getChangeType == StateChangeType.UPDATE).size > 0) {
          ms.getSCGlue.doSaveOrderComments(ms.scPanel._masterList)
          ms.showInfoMsg("Order comments saved successfully.. ", target)
          ms.scPanel._masterList.filter(_.getChangeType == StateChangeType.UPDATE).foreach(_.resetChangeType)
        }
      }
    } catch {
      case e: Exception => {
        log.error("doSaveOrderComments()  failed " ,e)
        ms.showErrorMsg("save order comments failed.. ", target)
      }
     
    }
  } //end of doSave

  /**Do back  to ParentView SupplierCommunication to DSD or Stock or OM Screen*/
  def doBacktoparentView(target: AjaxRequestTarget) = {
    var submitParameters: PageParameters = ms.pageParameters
    //reset the Stock order in session data 
    ms.pageParameters.set("paramIsFromSTAS",false)
    if(ms.omStockOrderNotify){
      submitParameters.set("paramOmStcokOrdNotify", true )
      submitParameters.set("paramView", RootAppConstants.ORDER_MAINTENANCE)
    }

    log.debug("Parent view is :" + ms.getScFilterEntity.parentView) 
    if (ms.getScFilterEntity.parentView != null) {
      ms.getScFilterEntity.parentView match {
        case RootAppConstants.DSD_ORDER_VIEW => { submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN) ; log.debug("Submit parameters for nagavation to  DSD Order screen in supplier communication screen " + submitParameters); ms.setResponsePage(classOf[DSDOrdScreen], submitParameters) }
        case RootAppConstants.STOCK_ORDER_NEW => {submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN) ;  log.debug("Submit parameters for nagavation to  Stock Order screen in supplier communication screen " + submitParameters); ms.setResponsePage(classOf[StockOrderScreen], submitParameters) }
        case RootAppConstants.STOCK_ASSIGNMENT_REDIRECT => {submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN) ; log.debug("Submit parameters for nagavation to  Stock Assignment screen in supplier communication screen " + submitParameters); ms.setResponsePage(classOf[StockAssignmentScreen], submitParameters) }
        case RootAppConstants.ORDER_MAINTENANCE => { submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN) ; log.debug(" Submit parameters for nagavation to  ORDER MAINTENANCE screen in supplier communication screen " + submitParameters); ms.setResponsePage(classOf[OMScreen], submitParameters) }
        case RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW => {submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN) ; log.debug("Submit parameters for nagavation to  Supplier Assignment screen in supplier communication screen " + submitParameters); ms.backToSupplierAssignment }
        case _ => log.info("No matching condition :" + ms.getScFilterEntity.parentView)
      }
    }
  } //end of doBacktoparentView

  def doBacktoStockAssignmentView(target: AjaxRequestTarget) = {
    var submitParameters: PageParameters = ms.pageParameters
    log.debug("Parent view is :" + ms.getScFilterEntity.parentView)
    val session = ms.getSession().asInstanceOf[RootSession]

    submitParameters = session.stockAssignmentSearchCriteria

    ms.setResponsePage(classOf[StockAssignmentScreen], submitParameters)

  }


  /** Responds to the button panel notify button action */
  def doNotifyOrder(target: AjaxRequestTarget) {
    log.info("Supplier Communication doNotifyOrders called......")
    ms.removeMsg(target)
    try {
      if (isSuppListEmpty) {
        //ufm-449
        var remArticles: ListBuffer[SAExportEntity] = new ListBuffer[SAExportEntity]()
        if (ms.getScFilterEntity().parentView.equals(RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW)) {
          val filterEntity = ms.getScFilterEntity()
          val saArtEntities = ms.getSCGlue.getIntrDayEntities4SA(filterEntity)
          val stockArtList = saArtEntities.filter { ele => ele.distType.equals(RootAppConstants.STOC_TYP) && ele.ordType.equals(RootAppConstants.BBST_TYP) && ele.IBC_KZ }
          val bbsuArtList = saArtEntities.filter { ele => ele.distType.equals(RootAppConstants.BBSU_TYP) && ele.ordType.equals(RootAppConstants.BBST_TYP) && ele.IBC_KZ }
          remArticles = saArtEntities.filter { ele => (ele.distType.equals(RootAppConstants.STOC_TYP) || ele.distType.equals(RootAppConstants.BBSU_TYP)) && ele.ordType.equals(RootAppConstants.BBST_TYP) && (!ele.IBC_KZ) }
          stockArtList.groupBy { ele => (ele.ordDate, ele.delDate, ele.projArtId, ele.dcNo) }.foreach { ele =>
            val check = ms.getSCGlue.deallow_unexp_stk_ibc(ele._2.head.ordDate, ele._2.head.delDate, ele._2.head.projArtId, ele._2.head.dcNo)
          }
          // update the order quantity to zero
          if (!bbsuArtList.isEmpty)
            ms.getSCGlue.updateIBC(bbsuArtList)
        }
        val res = if (remArticles.isEmpty && ms.getScFilterEntity().parentView.equals(RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW)) (-2, ListBuffer[String]().+=(ms.getKeyVal("rem_art_sa"))) else ms.getSCOperationHandler.doSendNotifyMessageToSuppliers(ms.scPanel._masterList)
        res._1 match {
          case 0  => { res._2.foreach(ms.showInfoMsg(_, target)) }
          case -1 => { ms.showInfoMsg("Notify processes Aborted ", target); res._2.foreach(ms.showInfoMsg(_, target)) }
          case -2 => { ms.showInfoMsg("Notify processes can't be processed as the articles are IntraDay Blocked ", target); res._2.foreach(ms.showInfoMsg(_, target)) }
          case _  => log.info("No matching condition :" + res)
        }
      }
    } catch {
      case e: Exception => {
        log.error(" doNotifyOrder()  failed " ,e)
        ms.showErrorMsg("Notify processes Aborted " + e, target)
      }
    }
  } //end of doNotifyOrders

  /** Responds to the button panel send order button action */
  def doSendOrder(target: AjaxRequestTarget, isSplitAllowed: Boolean = false) {
    log.info("Supplier Communication doSendOrder called......") 
    ms.removeMsg(target)
    try {
      /*in case of  rush new order then get the split order and append to the existing ms.scPanel._masterList */
      (ms.scFilterEnty.ordType.equalsIgnoreCase(RootAppConstants.RUSH_TYP) && isSplitAllowed) match {
        case true => {
          val lbOrds = ms.getSCOperationHandler.createSplitOrd()
          !(lbOrds.isEmpty) match {
            case true => {
              var orders = new StringBuffer()
              lbOrds.foreach(ele => { orders.append(ele).append(",") })
              if (orders != null && orders.length() > 0) { orders.deleteCharAt(orders.lastIndexOf(",")) }
              (!(ms.scPanel._masterList.isEmpty) && orders.length() > 0) match {
                case true => {
                  ms.scPanel._masterList.head.ordNo = ms.scPanel._masterList.head.ordNo + " ," + orders.toString()
                  ms.scPanel._masterList.head.ordNumInCond = ms.scPanel._masterList.head.ordNumInCond + " ," + orders.toString()
                }
                case _ => /*nothing to do */
              }
            }
            case _ => /*nothing to do */
          } // end of match 
        } // end of  match    
        case _ => /*nothing to do */
      } // end of  match        
      if (checkIsValidOperation(target, ms.scPanel._masterList)) {
        //ufm-449
        var remArticles: ListBuffer[SAExportEntity] = new ListBuffer[SAExportEntity]()
        if (ms.getScFilterEntity().parentView.equals(RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW)) {
          val filterEntity = ms.getScFilterEntity()
          val saArtEntities = ms.getSCGlue.getIntrDayEntities4SA(filterEntity)
          val stockArtList = saArtEntities.filter { ele => ele.distType.equals(RootAppConstants.STOC_TYP) && ele.ordType.equals(RootAppConstants.BBST_TYP) && ele.IBC_KZ }
          val bbsuArtList = saArtEntities.filter { ele => ele.distType.equals(RootAppConstants.BBSU_TYP) && ele.ordType.equals(RootAppConstants.BBST_TYP) && ele.IBC_KZ }
          remArticles = saArtEntities.filter { ele => (ele.distType.equals(RootAppConstants.STOC_TYP) || ele.distType.equals(RootAppConstants.BBSU_TYP)) && ele.ordType.equals(RootAppConstants.BBST_TYP) && (!ele.IBC_KZ) }
          stockArtList.groupBy { ele => (ele.ordDate, ele.delDate, ele.projArtId, ele.dcNo) }.foreach { ele =>
            val check = ms.getSCGlue.deallow_unexp_stk_ibc(ele._2.head.ordDate, ele._2.head.delDate, ele._2.head.projArtId, ele._2.head.dcNo)
          }
          // update the order quantity to zero
          if (!bbsuArtList.isEmpty)
            ms.getSCGlue.updateIBC(bbsuArtList)
        }
        //UFM-531 supplier Exchange for OMSO  here we are sending suppliers which are not more supplier  exchange OMSO 
        val res = if (remArticles.isEmpty && ms.getScFilterEntity().parentView.equals(RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW)) (-2, ListBuffer[String]().+=(ms.getKeyVal("rem_art_sa"))) else ms.getSCOperationHandler.doSendOrderMessageToSuppliers(ms.scPanel._masterList.filter(_.isFromStockOrder==false))
        res._1 match {
          case 0 => {
            /**Handling EdI messages */
            res._2.filter(ele => (ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach(ms.showInfo(_, target))
            res._2.filterNot(ele => (ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach(ms.showInfoMsg(_, target))
            if (ms.scPanel.orderedStatus) setOrderedStatus(target)
          }
          case -1 => { ms.showInfoMsg("Send Order processes Aborted ", target); res._2.foreach(ms.showInfoMsg(_, target)) }
          case -2 => { ms.showInfoMsg("Send  Order processes can't be processed as the articles are IntraDay Blocked ", target); res._2.foreach(ms.showInfoMsg(_, target)) }
          case _  => log.info("No matching condition :" + res)
        }
      }
    } catch {
      case e: Exception => {
        log.error(" doSendOrder() failed " ,e)
        ms.showErrorMsg("Send Order processes Aborted " + e, target)
      }
    }
  } //end of doSendOrders

  //UFM-531 supplier Exchange for OMSO
  def exportStocOrdersFromOM(target: AjaxRequestTarget):Int = {
    var result = 0
    var result1 = 0
    var result2 = 0
    var finalResult=0
    var msg = new ListBuffer[String]()
    var messages = (result, ListBuffer[String]())

    val filterEntity = ms.getScFilterEntity()
    if (filterEntity.ordNoInCondition4Stock != null && !filterEntity.ordNoInCondition4Stock.equals("")) {

      val stockEntities = ms.getSCGlue.getEntities(filterEntity.ordNoInCondition4Stock, filterEntity.puar)

      val StockOrders = stockEntities.filter(_.ordTyp == RootAppConstants.STOC_TYP)

      if (StockOrders.size > 0) {
        try {
          synchronized {
            StockOrders.toList.groupBy(_.delDay).foreach {
              ele =>
                {
                  var ordList = ele._2.map(_.ordNo)
                  var orderNTid = ele._2.map(ele => (ele.ordNo, ele.execId))
                  log.debug("Supplier Exchange export for stoc order  triggered")
                  val res = doExportOrders(RootAppConstants.STOC_TYP, ele._2.head.ordDay, ele._2.head.delDay, ele._2.head.suppNo, ele._2.head.sid, ordList, ele._2.head.puar)
                  if (res._1 != 0) result = res._1
                  messages._2.++=(res._2)

                  try {
                    messages._1 match {
                      case 0 => {
                        /**Handling EdI messages */
                        messages._2.filter(ele => (ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach(ms.showInfo(_, target))
                        messages._2.filterNot(ele => (ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach(ms.showInfoMsg(_, target))
                         if (! messages._2.contains("Export error file transfer for EDI") || messages._2.contains("Export error file transfer for VTO") || messages._2.contains("Export to Store not successfully processed") || (messages._2.contains("The Stock Order export was not successful")) || (messages._2.contains("Export to Store not successfully processed"))||messages._2.contains("Email sending is faild for the supplier because Email address is not found!")||messages._2.contains("FAX sending is faild for the supplier")||  (messages._2.contains("The Stock Order export was not successful"))) 
                         {
                           var retResult = 0
                            val con = RootApp.datasource.getConnection()
                            try {

                              con.setAutoCommit(false)

                              orderNTid.foreach { ele =>

                                val tidNProjArtId = ms.getSCGlue.getTid4StockOrder(ele._1, con)

                                tidNProjArtId.foreach { tid =>
                                  {
                                    val map4StocOrder = ms.getSCGlue.getidMap((tid.ord_tid, tid.projArtId), con)

                                    val distQty = map4StocOrder.map(_._2._7).sum

                                    if (tid.distQty > 0) {

                                      ms.getSCGlue.insertStockDistRecords(map4StocOrder, ele._2, con)
                                      //  ms.getSCGlue.doIns2Steuerung(tid.dcNo, tid.delDay, con)

                                    }

                                    ms.getSCGlue.doDelete(tid, con)
                                    /**
                                     * only when  all the articles are deleted from the order then
                                     * update the bestell_status column in  zb_bestellung to 'PRE_DEL'
                                     */

                                    if (ms.getSCGlue.canOrdDel(tid.ord_tid, con)) {
                                      ms.getSCGlue.canOrdDel4(tid, con)
                                    } // end of if 

                                  }

                                }

                              }
                              con.commit()
                            } catch {
                              case e: Exception => {
                                retResult = -1
                                finalResult= -1
                                log.error("Data sync operation of Order save/update is failed:", e)
                                con.rollback()
                                throw e
                              }
                            } finally {
                              /* do finally operations */
                              if (con != null) con.close()
                            } //end of try
                            retResult

                        }
                         else{
                            ms.showInfoMsg("Send Order processes Aborted ", target); messages._2.foreach(ms.showInfoMsg(_, target)) 
                            finalResult= -1
                           
                         }
                      }
                      case -1 => { ms.showInfoMsg("Send Order processes Aborted ", target); messages._2.foreach(ms.showInfoMsg(_, target)) }
                      case _  => log.info("No matching condition :" + messages)
                    }
                  } //end of try
                  catch {
                    case e: Exception => log.error("Error occured in  exporting StockOrders   in Supplier Exchange", e)
                  }

                }
            }
          }
        } //end of try
        catch {
          case e: Exception => log.error("Error occured in  exporting StockOrders   in Supplier Exchange", e)
        }
      }

    }
    finalResult
  }

  /** To set Buttons in SCPanel disabled.*/
  def setOrderedStatus(target: AjaxRequestTarget) = {
    ms.buttonPanel.enableSendOrdStatus_=(false); ms.buttonPanel.enableSaveStatus_=(false); ms.buttonPanel.enableSplitOrdStatus_=(false)
    ms.scPanel.setBtnStatus(); ms.scPanel.isAllEmailSelected_=(false); ms.scPanel.isAllFaxSelected_=(false); ms.scPanel.isAllPDFSelected_=(false)
     if (ms.getScFilterEntity.ordNoInCondition4Stock != null && !ms.getScFilterEntity.ordNoInCondition4Stock.toString().trim().equals("")) {
        ms.scPanel._masterList.foreach { ele => {ele.isPdfCheck=false;ele.isEmailCheck=false;ele.isFaxCheck=false} }
     }
    target.add(ms.buttonPanel.wmc); target.add(ms.scPanel.wmc)
  }

  /** Responds to the button panel send order update button action */
  def doSendOrdUpd(target: AjaxRequestTarget) {
    log.info("SC Screen doSendOrderUpdate called......")
    ms.removeMsg(target)
    try {
      if (isSuppListEmpty) {
        val filterEntity = ms.getScFilterEntity()
        if (filterEntity.ordNoInCondition4Stock != null && !filterEntity.ordNoInCondition4Stock.toString().trim().equals("")) {
          if (filterEntity.ordNoInCondition != null && !filterEntity.ordNoInCondition.toString().trim().equals("") && filterEntity.ordNoInCondition4StockSupEx != null && !filterEntity.ordNoInCondition4StockSupEx.toString().trim().equals("")) {
            ms.getScFilterEntity().ordNoInCondition = filterEntity.ordNoInCondition4StockSupEx + "," + filterEntity.ordNoInCondition
            filterEntity.ordNoInCondition = filterEntity.ordNoInCondition4StockSupEx + "," + filterEntity.ordNoInCondition
            ms.getScFilterEntity().ordNoInCondition4StockSupEx = ""
            filterEntity.ordNoInCondition4StockSupEx = ""
          }
        }

        val res = ms.getSCOperationHandler.doSendOrderUpdateMessageToSuppliers(ms.scPanel._masterList.filterNot(_.isFromStockOrder))
        res._1 match {
          case 0 => {
            res._2.foreach(ms.showInfoMsg(_, target))
            if (ms.scPanel.orderedStatus) setOrderedStatus(target)
          }
          case 1  => ms.showInfoMsg("Send Order Update processes done Successfully.", target)
          case -1 => { ms.showInfoMsg("Send Order Update processes Aborted ", target); res._2.foreach(ms.showInfoMsg(_, target)) }
          case _  => log.info("No matching condition :" + res)
        }
      }
    } catch {
      case e: Exception => {
        log.error(" doSendOrderUpdate() failed " ,e)
        ms.showErrorMsg("Send Order Update processes Aborted " + e, target)
      }
    }
  } //end of doSendOrders

  def isSuppListEmpty = ms.scPanel != null && ms.scPanel._masterList.size > 0

  def checkAllSupSel4Order(supList: ListBuffer[SCEntity]): String = {
    var mesg = ""
    supList.foreach(supEnty => {
      (supEnty.isEmailCheck || supEnty.isFaxCheck || supEnty.isPdfCheck || supEnty.isEdiCheck) match {
        case true => /**/
        case _ => mesg = mesg + supEnty.supNo + ","
      }
    })
    if (mesg.size > 1) mesg = mesg.dropRight(1)
    mesg
  }
  /**If parent view is Supplier assignment then all suppliers need to be ordered, if any supplier is unselected then info message need to be shown*/
  def checkIsValidOperation(target: AjaxRequestTarget, supList: ListBuffer[SCEntity]): Boolean = {
    var res = true
    if (ms.scFilterEnty.parentView == RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW) {
      val suppNrs = checkAllSupSel4Order(supList)
      if (suppNrs.size > 0) { res = false; ms.showInfoMsg(ms.getKeyValue("selAtLeastOneCommChanel", HashMap("suppNo" -> suppNrs)), target) }
    }
    if (res) {
      var uncheckedEdiSupp = ""
      supList.foreach(supEnty => { if (supEnty.isEDIAllowed && !supEnty.isEdiCheck) uncheckedEdiSupp = uncheckedEdiSupp + supEnty.supNo + "," })
      if (uncheckedEdiSupp.size > 1) { res = false; ms.showInfoMsg(ms.getKeyValue("ediCheckManditory", HashMap("suppNr's" -> uncheckedEdiSupp.dropRight(1))), target) }
    }
    res
  }

    //UFM-531 supplier Exchange for OMSO for new generated stock orders
     def doExportOrders(ordType: String, ordDay: Date, delDay: Date, suppNo: Int, sid: Int, ordList: List[Long], puar: Int,projId:Long=0L,dcDeldate:Date=null): (Int, ListBuffer[String]) = {
    var res = (0, ListBuffer[String]())
    try {
      log.info(" EXPORT supplier Exchange for OMSO started at " + DateUtil.dateTimewithSecsFormat.format(new java.util.Date()))

      res = callSupplierComm4Stoc(ordType, ordDay, delDay, ordList, puar, RootAppConstants.SEND_ORDER_MODE, sid, suppNo, projId = projId, dcDeldate = dcDeldate)

      log.info(" EXPORT supplier Exchange for OMSO ended at " + DateUtil.dateTimewithSecsFormat.format(new Date()))

    } catch {
      case e: Exception => {
        log.error("F EXPORT failed for supplier Exchange for OMSO  ", e)
      }
    }
    res
  }

      //UFM-531 supplier Exchange for OMSO for new generated stock orders
  def callSupplierComm4Stoc(ordType: String, ordDate: Date, delDate: Date, ordNums: List[Long], puar: Int, mode: String, strHierLfd: Int = 0, suppNo: Int = 0, isSplitAllowed: Boolean = false, isResendOnly: Boolean = false, projId: Long = 0L, dcDeldate: Date = null): (Int, ListBuffer[String]) = {
    log.debug("callSupplierComm from supplier Exchange for OMSO on " + mode)
    var res = (0, ListBuffer[String]())
    try {
      var submitParameters: PageParameters = new PageParameters
      var res1 = (0, ListBuffer[String]())
      val dtFmt = RootApp.dateFormat
      val orders = new StringBuffer()
      val messages = ListBuffer[String]()
      var msg = ListBuffer[String]()
      val message: String = ""

      ordNums.foreach(ele =>
        {
          orders.append(ele).append(",")
        })

      if (orders != null && orders.length() > 0) { orders.deleteCharAt(orders.lastIndexOf(",")) }

      ordType match {
        case RootAppConstants.RUSH_TYP => {
          submitParameters.set("paramView", RootAppConstants.FILE_UPLOAD_RUSH_ORDER)
          submitParameters.set("paramProjId", projId)

          if (dcDeldate != null)
            submitParameters.set("paramDCDeldate", dtFmt.format(dcDeldate))
          else
            submitParameters.set("paramDCDeldate", "")

        }
        case RootAppConstants.STOC_TYP =>
          {
            submitParameters.set("paramView", RootAppConstants.FILE_UPLOAD_STOC_ORDER)
          }

        case _ => //Nothing
      }

      submitParameters.set("paramMode", mode)
      submitParameters.set("paramPuar", puar)
      submitParameters.set("paramSlHierNo", RootApp.vl_HierLfd)
      submitParameters.set("paramSlNo", RootApp.vl)
      submitParameters.set("paramOrdType", ordType)
      submitParameters.set("isSplitAllowed", isSplitAllowed)
      submitParameters.set("paramResend", isResendOnly)
      submitParameters.set("paramOrdDate", dtFmt.format(ordDate))
      submitParameters.set("paramdelDate", dtFmt.format(delDate))
      submitParameters.set("paramOrdNoInCondition", orders.toString())
      log.info("Submit parameters for supplier Exchange for OMSO Export for" + ordType + "  submitParameters")
      val scFilterEnty = prepareEntity(submitParameters)
      if (scFilterEnty != null) {
        val scObj = new SCGlue(scFilterEnty)
        val scOpHandler = new SCOperationHandlerExport(scFilterEnty, ms.rootSession)
        var scEntityList = scObj.findOrderingCommunicationData()
        scEntityList = scEntityList.map {
          ele =>
            ele.isPdfCheck = true
            ele
        }

        if (!scEntityList.isEmpty) {
          res1 = scOpHandler.doSendOrderMessageToSuppliers(scEntityList)
        }
      }
      res = (res1._1, res1._2.++(msg))
    } catch {
      case e: Exception => {
        log.error("call supplier communication  for supplier Exchange for OMSO loading process failed:", e)
      }
    }
    res

  }

  /**Prepare Entity with ScFilterEntity*/
  def prepareEntity(pageParameters: PageParameters) = {
    var entity: SCFilterEntity = null
    try {
      val paramOrdType = pageParameters.get("paramOrdType").toString()
      val paramParentView = pageParameters.get("paramView").toString()
      if (paramOrdType != null && paramParentView != null) {
        entity = SCFilterEntity(paramOrdType, paramParentView)
        entity.mode_=(pageParameters.get("paramMode").toString())
        entity.puar_=(if (pageParameters.get("paramPuar").isNull()) 0 else pageParameters.get("paramPuar").toInt())
        entity.ordNoInCondition_=(pageParameters.get("paramOrdNoInCondition").toString())
        entity.userID_=(ms.rootSession.userId.trim())
        entity.slHierNo_=(pageParameters.get("paramSlHierNo").toInt())
        entity.slNo_=(pageParameters.get("paramSlNo").toInt())
        val cutoffTime = if (pageParameters.get("paramCutOff").isNull()) 0 else pageParameters.get("paramCutOff").toInt()
        entity.cutoffTime_=(cutoffTime)
        val pOrdDate = pageParameters.get("paramOrdDate").toString()
        entity.ordDate_=(if (pOrdDate != null && !pOrdDate.equals("EMPTY") && !pOrdDate.equals("")) RootApp.dateFormat.parse(pOrdDate) else null)
        val pDelDate = pageParameters.get("paramdelDate").toString()
        entity.deliveryDate_=(if (pDelDate != null && !pDelDate.equals("EMPTY") && !pDelDate.equals("")) RootApp.dateFormat.parse(pDelDate) else null)
        entity.isFromFileUpload=true
        entity.ordType match {
          case RootAppConstants.RUSH_TYP => {
            val pDCDelDate = pageParameters.get("paramDCDeldate").toString()
        entity.DelDateDC_=(if (pDCDelDate != null && !pDCDelDate.equals("EMPTY") && !pDCDelDate.equals("")) RootApp.dateFormat.parse(pDCDelDate) else null)
            entity.reqcomment = false
            log.debug("prepareEntity for " + entity.ordType + " : " + entity)
          }
          case RootAppConstants.STOC_TYP =>
            {
              entity.reqcomment = true
            }
          case RootAppConstants.DSD_TYP => {
            entity.storeHierNo_=(pageParameters.get("paramStoreHierNo").toInt())
            entity.sid_=(pageParameters.get("paramSid").toInt())
            entity.supNo_=(pageParameters.get("paramSupNo").toInt())
            entity.sidName_=(pageParameters.get("paramSidName").toString())
          }
          case _ => {
            log.error("No matching order type for " + entity.ordType)
          }
        } //end of match
      } else {
        log.error("Missing required parameters in supplier communication entity")
      }
    } catch {
      case e: Exception => {
        log.error("supplier communication loading process failed:", e)
      }
    }
    entity
  } //end of prepareEntity


  
  

  
  
  
  
}//end class