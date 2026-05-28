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
import net.metrosystems.base.web.RootAppConstants.RUSH_TYP
import net.metrosystems.ufm.supplierassignment.entity.SACUDGlue
import net.metrosystems.ufm.supplierassignment.entity.SASelFilterEntity
import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
import net.metrosystems.ufm.suppliercommunication.entity.SCGlue
import net.metrosystems.ufm.suppliercommunication.handlers.SCOperationHandlerExport
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.preorderingDistribution.PreOrderingDistScreen
import org.apache.wicket.ajax.AjaxRequestTarget

@serializable
class PreOrderBbxdExport(ms:PreOrderingDistScreen) {

  
   var exportGlue: PreOrderExportGlue = null
  def getPreOrdExportGlue(): PreOrderExportGlue = {
    if (exportGlue == null) exportGlue = new PreOrderExportGlue()
    exportGlue
  }

  /**Export the BBXD project for the given cut off time*/
  def doExportBBXDProject(preOrdExpEntity: PreOrderExportEntity,userId:String,session:RootSession,target: AjaxRequestTarget) {
     try {
    val recInfo = " Project " + preOrdExpEntity.proId + " order date:" + preOrdExpEntity.ordDate + " del Date:" + preOrdExpEntity.delDate + " cutoff:" + preOrdExpEntity.cutOff
      log.info("PRE_ORDER doExportBBXDProject started at " + DateUtil.dateTimewithSecsFormat.format(new Date()) +
        recInfo)
        val proExpStatus = getPreOrdExportGlue.getOrdStatusOfPro4Export(preOrdExpEntity)     
       if (proExpStatus._1) callSupplierCommunication(preOrdExpEntity,userId,session,target)
     // else if (!proExpStatus._1 && proExpStatus._2) callAutoExport4StockOrder(preOrdExpEntity)
       else if (!proExpStatus._1 && !proExpStatus._2) 
         {
         log.info("PRE_ORDER No orders found for " +   recInfo) 
         
         }
      log.info("PRE_ORDER doExportBBXDProject ended at " + DateUtil.dateTimewithSecsFormat.format(new Date()) + recInfo)
    } catch {
      case e: Exception => {log.error("doExportBBXDProject failed for ", e)
        }
    }
  }

/**Prepare Entity with ScFilterEntity*/
  def prepareEntity(pageParameters: PageParameters) = {
    var entity: SCFilterEntity = null
    try {

      val paramOrdType = pageParameters.get("paramOrdType").toString()
      val paramParentView = pageParameters.get("paramView").toString()
      if (paramOrdType != null && paramParentView != null) {
        entity = SCFilterEntity(paramOrdType, paramParentView)
        entity.userID_=(pageParameters.get("userId").toString())
        entity.isFromPreOrder=true 
        entity.preOrderID= pageParameters.get("preOrderId").toInt()

        entity.mode_=(pageParameters.get("paramMode").toString())
        entity.puar_=(if (pageParameters.get("paramPuar").isNull()) 0 else pageParameters.get("paramPuar").toInt())
        entity.slHierNo_=(pageParameters.get("paramSlHierNo").toInt())
        entity.slNo_=(pageParameters.get("paramSlNo").toInt())
        entity.ordNoInCondition_=(pageParameters.get("paramOrdNoInCondition").toString())

        val pOrdDate = pageParameters.get("paramOrdDate").toString()
        entity.ordDate_=(if (pOrdDate != null && !pOrdDate.equals("EMPTY") && !pOrdDate.equals("")) RootApp.dateFormat.parse(pOrdDate) else null)
        val pDelDate = pageParameters.get("paramdelDate").toString()
        entity.deliveryDate_=(if (pDelDate != null && !pDelDate.equals("EMPTY") && !pDelDate.equals("")) RootApp.dateFormat.parse(pDelDate) else null)
        val pDcDelDate = pageParameters.get("paramdcdelDate").toString()
        entity.corrDelDateDC =(if (pDcDelDate != null && !pDcDelDate.equals("EMPTY") && !pDcDelDate.equals("")) RootApp.dateFormat.parse(pDcDelDate) else null)
        
        val pDelDateUntil = pageParameters.get("paramDelDateUntil").toString()
        entity.delDateUntil_=(if (pDelDateUntil != null && !pDelDateUntil.equals("EMPTY") && !pDelDateUntil.equals("")) RootApp.dateFormat.parse(pDelDateUntil) else null)

        entity.isSplitAllowed_=(pageParameters.get("isSplitAllowed").toBoolean())
        entity.isResendOnly_=(if (pageParameters.get("paramResend").isNull()) false else pageParameters.get("paramResend").toBoolean())
        if (!pageParameters.get("isDeliveryDateUpdate").isNull()) entity.isDeliveryDateUpdate_=(pageParameters.get("isDeliveryDateUpdate").toBoolean())
        val  isBBXD_DSD=pageParameters.get("isBBXD_DSD").toBoolean()
        log.debug("entity.isSplitAllowed:" + entity.isSplitAllowed)
        log.debug("entity.isResend:" + entity.isResendOnly)
        

        entity.ordType match {

          case RUSH_TYP => {
            val proId = if (pageParameters.get("paramProId").isNull()) 0 else pageParameters.get("paramProId").toInt()
            entity.projectID_=(proId)
            val supNo = if (pageParameters.get("paramSupNo").isNull()) 0 else pageParameters.get("paramSupNo").toInt()
            entity.supNo_=(supNo)
            val cutoffTime = if (pageParameters.get("paramCutOff").isNull()) 0 else pageParameters.get("paramCutOff").toInt()
            entity.cutoffTime_=(cutoffTime)
             if(isBBXD_DSD==true)
             entity.isBBXDDSDSupplier_= (true)  
            //entity.projectName_=(if (!pageParameters.get("paramProName").isNull()) pageParameters.get("paramProName").toString()  else "")
            entity.corrDelDateDC_=(if (!pageParameters.get("paramCorrDcDelDay").isNull()) RootApp.dateFormat.parse(pageParameters.get("paramCorrDcDelDay").toString()) else null)
            //entity.selStGroupId_=(pageParameters.get("storeGroupID").toString())
          }
          case _ => {
            log.error("No matching order type for " + entity.ordType)
          }
        }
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

  //schedule the SC screen
  def callSupplierCommunication(autoExportEntity: PreOrderExportEntity,userId:String,session:RootSession,target: AjaxRequestTarget) {
    log.debug("SA callSupplierComm() called for project " + autoExportEntity.proName) //Call Supplier Communication
        
     var BBXD_DSD:Boolean =false
    if ( autoExportEntity.proType == RootAppConstants.BBXDDSD)  BBXD_DSD=true
    else BBXD_DSD
    var submitParameters: PageParameters = new PageParameters
    submitParameters.set("isBBXD_DSD",BBXD_DSD)
    submitParameters.set("isSA", "true")
    submitParameters.set("paramProId", autoExportEntity.proId)
    submitParameters.set("paramProName", autoExportEntity.proName)
    submitParameters.set("paramCutOff", autoExportEntity.cutOff)
    submitParameters.set("paramPuar", autoExportEntity.puar)
    submitParameters.set("paramSlHierNo", autoExportEntity.slHierNo)
    submitParameters.set("paramSlNo", autoExportEntity.slNo)
    submitParameters.set("paramOrdDate", RootApp.dateFormat format autoExportEntity.ordDate toString)
    submitParameters.set("paramdelDate", RootApp.dateFormat format autoExportEntity.delDate toString)
    submitParameters.set("paramdcdelDate", RootApp.dateFormat format autoExportEntity.corrDcDelDay toString)
    
   // submitParameters.set("paramCorrDcDelDay", RootApp.dateFormat format autoExportEntity.corrDcDelDay toString)
    submitParameters.set("paramOrdType", RUSH_TYP)
    submitParameters.set("paramMode", RootAppConstants.SEND_ORDER_MODE)
    submitParameters.set("paramView", RootAppConstants.ORDER_MAINTENANCE)
    submitParameters.set("articlesWithQuantitiesEnabled", false)
    submitParameters.set("storesWithQuantitiesEnabled", false)
    submitParameters.set("userId",userId)
    submitParameters.set("preOrderId",autoExportEntity.preOrderID)
    // submitParameters.set("storeGroupID", if (autoExportEntity.storeGroupID != null || !autoExportEntity.storeGroupID.isEmpty()) autoExportEntity.storeGroupID else "")

    log.debug("Submit parameters for nagavation to supplier communication screen from SA Screen" + submitParameters)

    val scFilterEnty = prepareEntity(submitParameters)
    val recInfo = " Project " + autoExportEntity.proId + " order date:" + autoExportEntity.ordDate + " del Date:" + autoExportEntity.delDate + " cutoff:" + autoExportEntity.cutOff
     
    if (scFilterEnty != null) {
      val scObj = new SCGlue(scFilterEnty) 
      val scOpHandler = new SCOperationHandlerExport(scFilterEnty,session)
      val scEntityList = scObj.findOrderingCommunicationData
      if (!scEntityList.isEmpty) {
       val res= scOpHandler.doSendOrderMessageToSuppliers(scEntityList)
       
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
       if( (!res._2.contains("Export to MDLS/MMS DC successfully processed."))&& (res._2.contains("Export to Store successfully processed"))){
         
         
       }
     else if((res._2.contains("Export to MDLS failed! Technical message: ") && res._2.contains("Export to store failed! Technical message:"))||res._2.contains("Export error file transfer for EDI")||res._2.contains("Export error file transfer for VTO")){
        
       exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_PREORDER, res._2.toString(), RootAppConstants.PRIORITY_ERROR, recInfo)
      }
    } else log.error("Suppliers Data not found for this criteria " + scFilterEnty)
      log.debug("Automatic schedule of Supplier Assignment is completed !!!")
    } else log.error("Supplier communication ")
  } //end of callSupplierComm

  /*
 *  making parallel execution of task with future option in akka for auto export of StockOrder in BBXD 
*/
  def callAutoExport4StockOrder(preOrdExportEntity: PreOrderExportEntity) {
    try {
      log.debug("call to auto export for stock order in BBXD for each assortment" + preOrdExportEntity.proId )
      val assortmentExport4OnlyStockOrderList = new ListBuffer[PreOrderExportEntity]
      val deliveryDate = RootApp.dateFormat.format(preOrdExportEntity.delDate)
      val saSelFilterEntity = new SASelFilterEntity(Integer.parseInt(preOrdExportEntity.proId), preOrdExportEntity.proName, preOrdExportEntity.puar, preOrdExportEntity.ordDate, deliveryDate, preOrdExportEntity.cutOff.toString, false, false, null, null, null, null, null, "", null, preOrdExportEntity.corrDcDelDay)
      saSelFilterEntity.isSplitAllowed = preOrdExportEntity.isSplitAllowed
     // saSelFilterEntity.storeGroupID = if (autoExportEntity.storeGroupID != null) Some(Integer.parseInt(autoExportEntity.storeGroupID)) else None
      saSelFilterEntity.userID = "PreOrdExport"
      val result=new SACUDGlue(saSelFilterEntity).doExport()
      if(result._2) 
        {
           val recInfo = " Project " + preOrdExportEntity.proId + " order date:" + preOrdExportEntity.ordDate + " del Date:" + deliveryDate + " cutoff:" + preOrdExportEntity.cutOff.toString +"is failed"
           exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_AUTOEXPORT, recInfo, RootAppConstants.PRIORITY_INFO, null)
         
           }
    } catch {
      case e: Exception => log.error("callAutoExport4StockOrder", e)
    }
  }
}