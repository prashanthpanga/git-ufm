package net.metrosystems.ufm.preorderingDistribution.entity

import java.sql.PreparedStatement
import java.sql.SQLException
import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants.BBXD_TYP
import net.metrosystems.ufm.supplierassignment.entity.SACUDGlue
import net.metrosystems.ufm.supplierassignment.entity.SASelFilterEntity
import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
import net.metrosystems.ufm.suppliercommunication.entity.SCGlue
import net.metrosystems.ufm.suppliercommunication.handlers.SCOperationHandlerExport
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.ufm.preorderingDistribution.PreOrderingDistScreen
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.preorderingDistribution.PreOrderingDistScreen
import org.apache.wicket.ajax.AjaxRequestTarget
@serializable
class PreOrderExport(ms:PreOrderingDistScreen) {
  var exportGlue: PreOrderExportGlue = null
  def getAutoExportGlue(): PreOrderExportGlue = {
    if (exportGlue == null) exportGlue = new PreOrderExportGlue()
    exportGlue
  }
  var PreOrderStocStasExport:PreOrderStocStasExport =null
  def getPreOrderStocStasExport(): PreOrderStocStasExport = {
    if (PreOrderStocStasExport == null) PreOrderStocStasExport = new PreOrderStocStasExport(ms)
    PreOrderStocStasExport
  }

  var preOrdExpBBXD: PreOrderBbxdExport = null
  def getPreOrdExpBBXD(): PreOrderBbxdExport = {
    if (preOrdExpBBXD == null) preOrdExpBBXD = new PreOrderBbxdExport(ms)
    preOrdExpBBXD
  }
  
  var PreOrderDsdExport:PreOrderDsdExport =null
  def getPreOrderDsdExport(): PreOrderDsdExport = {
    if (PreOrderDsdExport == null) PreOrderDsdExport = new PreOrderDsdExport(ms)
    PreOrderDsdExport
  }

  /** exportBbxdProjects*/
  def exportBbxdProjects(bbxdExportslist: ListBuffer[PreOrderExportEntity], userId: String,session:RootSession,target: AjaxRequestTarget) = {

    bbxdExportslist.foreach(ele => {
      log.debug("PreOrdering BBXD Orders Export Process Started for Project" + ele) 
      getPreOrdExpBBXD.doExportBBXDProject(ele, userId,session,target: AjaxRequestTarget)
      log.debug("PreOrdering BBXD Orders Export Process ended for Project" + ele) 

    })
  }
  
  
  def exportStasProjects(stasExportslist: ListBuffer[PreOrderExportEntity], userId: String,ms:PreOrderingDistScreen,target: AjaxRequestTarget) = {
    stasExportslist.foreach(ele =>{
      
      if (ms.preOrderGlue.chkSTASProEligible4EXP(ele.ordDate, ele.delDate, 1, ele.proId.toInt,ele.preOrderID) && !ms.preOrderGlue.chkExpStatus(ele.ordDate, ele.delDate, 1.toString(), ele.proId.toInt,12)) getPreOrderStocStasExport().preOrderExportCentralStock(ele,target)
    
    })
  }
  
  
   def exportDSDProjects(dsdExportslist: ListBuffer[PreOrderExportEntity], userId: String,session:RootSession,target: AjaxRequestTarget) = {
    dsdExportslist.foreach(ele =>{
      getPreOrderDsdExport().doExportDSDProject(ele.proId.toLong, ele.delDate, ele.puar, ele.strlfd, ele.cutOff, ele.preOrderID,userId,session,target)
      
    })
  }

  /** method for Stoc orders Export for PReORder */
  
  def callSupplierCommForStocOrders(puar: Int, stkOrdNums: ListBuffer[Long], mode: String, session:RootSession, userId:String,target: AjaxRequestTarget) = {
    var submitParameters: PageParameters = new PageParameters
    val dtFmt = RootApp.dateFormat
    val orders = new StringBuffer()
    var stocOrdNumbers = new StringBuffer
    stkOrdNums.foreach(ele => {
      stocOrdNumbers.append(ele)
      stocOrdNumbers.append(",")
    })
    stocOrdNumbers = stocOrdNumbers.deleteCharAt(stocOrdNumbers.length() - 1)
    submitParameters.set("paramMode", mode)
    submitParameters.set("paramView", RootAppConstants.STOCK_ORDER_NEW)
    submitParameters.set("paramOrdType", RootAppConstants.STOC_TYP)
    submitParameters.set("paramPuar", puar.toString())
    submitParameters.set("paramOrdDate", dtFmt.format(DateUtil.getCurrentDate()))    
    submitParameters.set("paramOrdNoInCondition", stocOrdNumbers.toString())
    submitParameters.set("userId",userId)
    
    val scFilterEnty = prepareEntityForStoc(submitParameters)
    if (scFilterEnty != null) {
      val scObj = new SCGlue(scFilterEnty)
      val scOpHandler = new SCOperationHandlerExport(scFilterEnty,session)
      val scEntityList = scObj.findOrderingCommunicationData
      if (!scEntityList.isEmpty) {
        val res = scOpHandler.doSendOrderMessageToSuppliers(scEntityList)
         res._1 match {
          case 0 => {
            /**Handling EdI messages */
            res._2.filter(ele => ( ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach(ms.showInfo(_, target))
            res._2.filterNot(ele =>( ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach (ms.showInfoMsg(_, target))
            //if (ms.scPanel.orderedStatus) setOrderedStatus(target)
          }
          case -1 => { ms.showInfoMsg("Send Order processes Aborted ", target); res._2.foreach(ms.showInfoMsg(_, target)) }
          case _ => log.info("No matching condition :" + res)
        }

      } else log.error("Suppliers Data not found for this criteria " + scFilterEnty)
      log.debug("Automatic schedule of Supplier Assignment is completed !!!")
    } else log.error("Supplier communication ")
  }

  /**Prepare Entity with ScFilterEntity*/
  def prepareEntityForStoc(pageParameters: PageParameters) = {
    var entity: SCFilterEntity = null
    try {

      val paramOrdType = pageParameters.get("paramOrdType").toString()
      val paramParentView = pageParameters.get("paramView").toString()
      if (paramOrdType != null && paramParentView != null) {
        entity = SCFilterEntity(paramOrdType, paramParentView)        
        entity.userID_=(pageParameters.get("userId").toString())
        entity.mode_=(pageParameters.get("paramMode").toString())
        entity.puar_=(if (pageParameters.get("paramPuar").isNull()) 0 else pageParameters.get("paramPuar").toInt())
        // entity.slHierNo_=(pageParameters.get("paramSlHierNo").toInt())
        // entity.slNo_=(pageParameters.get("paramSlNo").toInt())
        entity.ordNoInCondition_=(pageParameters.get("paramOrdNoInCondition").toString())

        /*  val pOrdDate = pageParameters.get("paramOrdDate").toString()
        entity.ordDate_=(if (pOrdDate != null && !pOrdDate.equals("EMPTY") && !pOrdDate.equals("")) RootApp.dateFormat.parse(pOrdDate) else null)
        val pDelDate = pageParameters.get("paramdelDate").toString()
        entity.deliveryDate_=(if (pDelDate != null && !pDelDate.equals("EMPTY") && !pDelDate.equals("")) RootApp.dateFormat.parse(pDelDate) else null)
        val pDelDateUntil = pageParameters.get("paramDelDateUntil").toString()
        entity.delDateUntil_=(if (pDelDateUntil != null && !pDelDateUntil.equals("EMPTY") && !pDelDateUntil.equals("")) RootApp.dateFormat.parse(pDelDateUntil) else null)

        entity.isSplitAllowed_=(pageParameters.get("isSplitAllowed").toBoolean())
        entity.isResendOnly_=(if (pageParameters.get("paramResend").isNull()) false else pageParameters.get("paramResend").toBoolean())
        if (!pageParameters.get("isDeliveryDateUpdate").isNull()) entity.isDeliveryDateUpdate_=(pageParameters.get("isDeliveryDateUpdate").toBoolean())
        val  isBBXD_DSD=pageParameters.get("isBBXD_DSD").toBoolean()
        log.debug("entity.isSplitAllowed:" + entity.isSplitAllowed)
        log.debug("entity.isResend:" + entity.isResendOnly)*/
        entity.isFromPreOrder = true
        entity.reqcomment = true

      } else {
        log.error("Missing required parameters in supplier communication entity")
      }
      //end of match
    } catch {
      case e: Exception => {
        log.error("supplier communication loading process failed:", e)
      }
    }
    entity
  } //end of prepareEntity
  
  
 
}