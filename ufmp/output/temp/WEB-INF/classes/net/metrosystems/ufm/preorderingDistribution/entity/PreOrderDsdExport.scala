package net.metrosystems.ufm.preorderingDistribution.entity

import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.suppliercommunication.SCScreen
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import net.metrosystems.ufm.suppliercommunication.handlers.SCOperationHandlerExport
import net.metrosystems.ufm.suppliercommunication.entity.SCGlue
import scala.collection.mutable.ListBuffer
import java.util.Date
import net.metrosystems.ufm.preorderingDistribution.PreOrderingDistScreen
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.session.RootSession

/**
 * @author phaneendra.pappu
 */
@serializable
class PreOrderDsdExport(ms:PreOrderingDistScreen) {
  
 var exportGlue: PreOrderExportGlue = null
  def getPreOrdExportGlue(): PreOrderExportGlue = {
    if (exportGlue == null) exportGlue = new PreOrderExportGlue()
    exportGlue
  }
 var strSuppCombMap = Map[(Int, Int, String), ListBuffer[(Int, Int, String, Int, Long)]]()

  def doExportDSDProject(proId: Long, delDate: Date, puar: Int, strNum: Int, cutOff: Int, preOrderId:Int,userId:String,session:RootSession,target: AjaxRequestTarget) {
    val recInfo = " Project " + proId + " order date:" +  strNum + " del Date:" + delDate + "cutoff time No" + cutOff
    try {
      log.info("AUTO EXPORT doExportDSDProject started at " + DateUtil.dateTimewithSecsFormat.format(new Date()) + recInfo)
      val sIdList = getPreOrdExportGlue.getStrlfdForDsdAssortForSQ(proId.toString(), delDate, strNum,cutOff,preOrderId)
      strSuppCombMap = sIdList.groupBy(ele => (ele._1, ele._2, ele._3))
      strSuppCombMap.foreach(ele => {
        callSupplierCommForDSD(proId.toString(), delDate, puar, ele._1._1, ele._1._2, ele._1._3, cutOff,preOrderId,userId,session,target)
        log.info("AUTO EXPORT doExportDSDProject ended at " + DateUtil.dateTimewithSecsFormat.format(new Date()) + recInfo)
      })
    } catch {
      case e: Exception => {
        log.error("doExportDSDProject failed for " + recInfo, e)
      }
    }
  }

   def callSupplierCommForDSD(proId: String, delDate: Date, puar: Int, sId: Int, storeLfd: Int, sName: String, cutOff:Int, preOrderId:Int,userId:String,session:RootSession,target: AjaxRequestTarget) = {

    //Call Supplier Communication
    var submitParameters: PageParameters = new PageParameters
    var supplierNumbers = new StringBuffer
    val dtFmt = RootApp.dateFormat
    submitParameters.set("paramOrdType", RootAppConstants.DSD_TYP)
    //submitParameters.set("paramSupNo", suppNo)
    submitParameters.set("paramdelDate", dtFmt.format(delDate))
    submitParameters.set("paramOrdDate", dtFmt.format(DateUtil.getCurrentDate()))
    submitParameters.set("paramDelDateUntil", dtFmt.format(DateUtil.getCurrentDate()))
    submitParameters.set("paramSlHierNo", RootApp.vl_HierLfd)
    submitParameters.set("paramPuar", puar)
    submitParameters.set("paramStoreHierNo", storeLfd)
    submitParameters.set("paramSid", sId)
    submitParameters.set("paramSidName", sName)
    // submitParameters.set("paramOrdNoInCondition", ordNum)
    submitParameters.set("paramSlNo", RootApp.vl)
    submitParameters.set("paramMode", RootAppConstants.SEND_ORDER_MODE)
    submitParameters.set("paramView", RootAppConstants.DSD_ORDER_NEW_VIEW)
    submitParameters.set("projID", proId)
    submitParameters.set("cutOffTime", cutOff)
    submitParameters.set("preOrderId",preOrderId)
    submitParameters.set("userId",userId)
    
    // ms.pageParameters.set("paramMode", mode)

    log.info("Submit parameters for Auto Export of DSD Order" + submitParameters)
    val scFilterEnty = prepareEntity(submitParameters)
    if (scFilterEnty != null) {
      val scObj = new SCGlue(scFilterEnty)
      val scOpHandler = new SCOperationHandlerExport(scFilterEnty,session)
      strSuppCombMap.get((sId, storeLfd, sName)).get.foreach(ele => {
        supplierNumbers.append(ele._4)
        supplierNumbers.append(",")
      })
      supplierNumbers = supplierNumbers.deleteCharAt(supplierNumbers.length() - 1)
      val scEntityList = scObj.findOrderingCommunicationDataForDsd(supplierNumbers)
      if (!scEntityList.isEmpty) {
        val resu = scOpHandler.doSendOrderMessageToSuppliers(scEntityList)
        if (resu._2.contains("Export error file transfer for EDI") || resu._2.contains("Export error file transfer for VTO") || resu._2.contains("Export to Store not successfully processed") || (resu._2.contains("The DSD export was not successful")) || (resu._2.contains("Export to Store not successfully processed"))||resu._2.contains("Email sending is faild for the supplier because Email address is not found!")||resu._2.contains("FAX sending is faild for the supplier")||  (resu._2.contains("The DSD export was not successful"))) {
        scObj.failedToExport(proId:String,delDate,storeLfd,supplierNumbers,cutOff)
          // RootApp.glue.UpdateAutoExpReleaseStatus(proId, 1, 4)
        ms.showInfo("DSD orders failed for"+proId+"for del date"+delDate+"for Store"+storeLfd+"", target)
          exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_AUTOEXPORT, resu._2.toString(), RootAppConstants.PRIORITY_INFO, null)
        } 
        else{
          resu._2.filter(ele => ( ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach(ms.showInfo(_, target))
            resu._2.filterNot(ele =>( ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach (ms.showInfoMsg(_, target))
            
        }
      }
    }
  } //end of callSupplierCommFromSQ

  /**Prepare Entity with ScFilterEntity*/
  def prepareEntity(pageParameters: PageParameters) = {
    var entity: SCFilterEntity = null
    try {
      val paramOrdType = pageParameters.get("paramOrdType").toString()
      val paramParentView = pageParameters.get("paramView").toString()
      if (paramOrdType != null && paramParentView != null) {
        entity = SCFilterEntity(paramOrdType, paramParentView)
        entity.projectID_=(pageParameters.get("projID").toLong())
        entity.cutoffTime_=(pageParameters.get("cutOffTime").toInt())
        entity.mode_=(pageParameters.get("paramMode").toString())
        entity.puar_=(if (pageParameters.get("paramPuar").isNull()) 0 else pageParameters.get("paramPuar").toInt())
        entity.slHierNo_=(pageParameters.get("paramSlHierNo").toInt())
        entity.slNo_=(pageParameters.get("paramSlNo").toInt())
        //entity.ordNoInCondition_=(pageParameters.get("paramOrdNoInCondition").toString())
        entity.userID_=(pageParameters.get("userId").toString())
        entity.isFromPreOrder=true
        entity.preOrderID= pageParameters.get("preOrderId").toInt()

        val pOrdDate = pageParameters.get("paramOrdDate").toString()
        entity.ordDate_=(if (pOrdDate != null && !pOrdDate.equals("EMPTY") && !pOrdDate.equals("")) RootApp.dateFormat.parse(pOrdDate) else null)
        val pDelDate = pageParameters.get("paramdelDate").toString()
        entity.deliveryDate_=(if (pDelDate != null && !pDelDate.equals("EMPTY") && !pDelDate.equals("")) RootApp.dateFormat.parse(pDelDate) else null)
        entity.reqcomment = false

        entity.ordType match {
          case RootAppConstants.DSD_TYP => {
            entity.storeHierNo_=(pageParameters.get("paramStoreHierNo").toInt())
            entity.sid_=(pageParameters.get("paramSid").toInt())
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
}