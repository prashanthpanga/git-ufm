package net.metrosystems.ufm.autoexport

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
import java.sql.CallableStatement

class AutoExportBBXD() {
 var exportGlue: AutoExportGlue = null
  def getAutoExportGlue(): AutoExportGlue = {
    if (exportGlue == null) exportGlue = new AutoExportGlue()
    exportGlue
  }

  /**Export the BBXD project for the given cut off time*/
  def doExportBBXDProject(autoExpEntity: AutoExportEntity) {
    val recInfo = " Project " + autoExpEntity.proId + " order date:" + autoExpEntity.ordDate + " del Date:" + autoExpEntity.delDate + " cutoff:" + autoExpEntity.cutOff + "Store grp Id"+ autoExpEntity.storeGroupID
    try {

      log.info("AUTO EXPORT doExportBBXDProject started at " + DateUtil.dateTimewithSecsFormat.format(new Date()) + recInfo)
      //ufm -449 demand
      val saArtEntities = getAutoExportGlue.getIntrDayEntities4SA(autoExpEntity)
      val stockArtList = saArtEntities.filter { ele => ele.distType.equals(RootAppConstants.STOC_TYP) && ele.ordType.equals(RootAppConstants.BBST_TYP) && ele.IBC_KZ }
      val bbsuArtList = saArtEntities.filter { ele => ele.distType.equals(RootAppConstants.BBSU_TYP) && ele.ordType.equals(RootAppConstants.BBST_TYP) && ele.IBC_KZ }
      stockArtList.groupBy { ele => (ele.ordDate, ele.delDate, ele.projArtId, ele.dcNo) }.foreach { ele =>
        val check = getAutoExportGlue.deallow_unexp_stk_ibc(ele._2.head.ordDate, ele._2.head.delDate, ele._2.head.projArtId, ele._2.head.dcNo)
      }
      // update the order quantity to zero
      if (!bbsuArtList.isEmpty)
        getAutoExportGlue.updateIBC(bbsuArtList)  
        val proExpStatus = getAutoExportGlue.getOrdStatusOfPro4Export(autoExpEntity)     
       if (proExpStatus._1) callSupplierCommunication(autoExpEntity)
      else if (!proExpStatus._1 && proExpStatus._2) callAutoExport4StockOrder(autoExpEntity)
       else if (!proExpStatus._1 && !proExpStatus._2) 
         {
         if(!RootApp.glue.projStatusCheck(autoExpEntity.proId, autoExpEntity.cutOff)._2)RootApp.glue.UpdateAutoExpReleaseStatus(autoExpEntity.proId,autoExpEntity.cutOff,5) 
         log.info("AUTO EXPORT No orders found for " +   recInfo) 
         
         }
      log.info("AUTO EXPORT doExportBBXDProject ended at " + DateUtil.dateTimewithSecsFormat.format(new Date()) + recInfo)
    } catch {
      case e: Exception => {log.error("doExportBBXDProject failed for "+recInfo, e)
        }
    }
  }
  
   
   
   /**
   * writes messages to table
   */
  def deallow_unexp_stk_ibc(orderDay:java.util.Date) = {
    var cStmt: CallableStatement = null
     val con = RootApp.datasource.getConnection()     
     try{
     //zb150k01.deallow_unexp_stk_ibc (pi_best_dat IN DATE);
    cStmt = con.prepareCall("{call zb150k01.deallow_unexp_stk_ibc(?)}")
    cStmt.setDate(1, DateUtil.toSqlDate(orderDay))
    cStmt.execute()
     }
    catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (cStmt != null) cStmt.close()
      if (con != null) con.close()
    } //end of finally
  }
  //def setO

/**Prepare Entity with ScFilterEntity*/
  def prepareEntity(pageParameters: PageParameters) = {
    var entity: SCFilterEntity = null
    try {

      val paramOrdType = pageParameters.get("paramOrdType").toString()
      val paramParentView = pageParameters.get("paramView").toString()
      if (paramOrdType != null && paramParentView != null) {
        entity = SCFilterEntity(paramOrdType, paramParentView)
        //prepareEntity(entity)
        entity.userID_=("AUTO_EXPORT")

        entity.mode_=(pageParameters.get("paramMode").toString())
        entity.puar_=(if (pageParameters.get("paramPuar").isNull()) 0 else pageParameters.get("paramPuar").toInt())
        entity.slHierNo_=(pageParameters.get("paramSlHierNo").toInt())
        entity.slNo_=(pageParameters.get("paramSlNo").toInt())
        entity.ordNoInCondition_=(pageParameters.get("paramOrdNoInCondition").toString())

        val pOrdDate = pageParameters.get("paramOrdDate").toString()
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
        log.debug("entity.isResend:" + entity.isResendOnly)
        entity.isFromAutoExport = true

        entity.ordType match {

          case BBXD_TYP => {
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
            entity.selStGroupId_=(pageParameters.get("storeGroupID").toString())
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
  def callSupplierCommunication(autoExportEntity: AutoExportEntity) {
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
   // submitParameters.set("paramCorrDcDelDay", RootApp.dateFormat format autoExportEntity.corrDcDelDay toString)
    submitParameters.set("paramOrdType", "BBXD")
    submitParameters.set("paramMode", "SEND_ORDER_MODE")
    submitParameters.set("paramView", "SUPPLIER_ASSIGNMENT_VIEW")
    submitParameters.set("articlesWithQuantitiesEnabled", false)
    submitParameters.set("storesWithQuantitiesEnabled", false)
    submitParameters.set("storeGroupID", if (autoExportEntity.storeGroupID != null) autoExportEntity.storeGroupID else "")

    log.debug("Submit parameters for nagavation to supplier communication screen from SA Screen" + submitParameters)

    val scFilterEnty = prepareEntity(submitParameters)
    if (scFilterEnty != null) {
      val scObj = new SCGlue(scFilterEnty) 
      val scOpHandler = new SCOperationHandlerExport(scFilterEnty)
      val scEntityList = scObj.findOrderingCommunicationData
      if (!scEntityList.isEmpty) {
       val resu= scOpHandler.doSendOrderMessageToSuppliers(scEntityList)
       if( (!resu._2.contains("Export to MDLS/MMS DC successfully processed."))&& (resu._2.contains("Export to Store successfully processed"))){
      if(!RootApp.glue.projStatusCheck(autoExportEntity.proId, autoExportEntity.cutOff)._2) RootApp.glue.UpdateAutoExpReleaseStatus(autoExportEntity.proId,autoExportEntity.cutOff,3)
     }
       else if( (resu._2.contains("Export to MDLS/MMS DC successfully processed."))&& (resu._2.contains("Export to Store successfully processed"))){
      if(!RootApp.glue.projStatusCheck(autoExportEntity.proId, autoExportEntity.cutOff)._2) RootApp.glue.UpdateAutoExpReleaseStatus(autoExportEntity.proId,autoExportEntity.cutOff,3)
     }
     else if((resu._2.contains("Export to MDLS failed! Technical message: ") && resu._2.contains("Export to store failed! Technical message:"))||resu._2.contains("Export error file transfer for EDI")||resu._2.contains("Export error file transfer for VTO")){
        RootApp.glue.UpdateAutoExpReleaseStatus(autoExportEntity.proId,autoExportEntity.cutOff,4) 
       exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_AUTOEXPORT, resu._2.toString(), RootAppConstants.PRIORITY_INFO, null)
      }
    } else log.error("Suppliers Data not found for this criteria " + scFilterEnty)
      log.debug("Automatic schedule of Supplier Assignment is completed !!!")
    } else log.error("Supplier communication ")
  } //end of callSupplierComm

  /*
 *  making parallel execution of task with future option in akka for auto export of StockOrder in BBXD 
*/
  def callAutoExport4StockOrder(autoExportEntity: AutoExportEntity) {
    try {
      log.debug("call to auto export for stock order in BBXD for each assortment" + autoExportEntity.proId + " " + autoExportEntity.proName)
      val assortmentExport4OnlyStockOrderList = new ListBuffer[AutoExportEntity]
      val deliveryDate = RootApp.dateFormat.format(autoExportEntity.delDate)
      val saSelFilterEntity = new SASelFilterEntity(Integer.parseInt(autoExportEntity.proId), autoExportEntity.proName, autoExportEntity.puar, autoExportEntity.ordDate, deliveryDate, autoExportEntity.cutOff.toString, false, false, null, null, null, null, null, "", null, autoExportEntity.corrDcDelDay)
      saSelFilterEntity.isSplitAllowed = autoExportEntity.isSplitAllowed
      saSelFilterEntity.storeGroupID = if (autoExportEntity.storeGroupID != null) Some(Integer.parseInt(autoExportEntity.storeGroupID)) else None
      saSelFilterEntity.userID = "AutoExport"
      val result=new SACUDGlue(saSelFilterEntity).doExport()
      if(result._2) 
        {
        if(!RootApp.glue.projStatusCheck(autoExportEntity.proId, autoExportEntity.cutOff)._2) RootApp.glue.UpdateAutoExpReleaseStatus(autoExportEntity.proId,autoExportEntity.cutOff,3)
        }
         else 
           {
           RootApp.glue.UpdateAutoExpReleaseStatus(autoExportEntity.proId,autoExportEntity.cutOff,4)
           val recInfo = " Project " + autoExportEntity.proId + " order date:" + autoExportEntity.ordDate + " del Date:" + deliveryDate + " cutoff:" + autoExportEntity.cutOff.toString +"is failed"
           exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_AUTOEXPORT, recInfo, RootAppConstants.PRIORITY_INFO, null)
         
           }
    } catch {
      case e: Exception => log.error("callAutoExport4StockOrder", e)
    }
  }

 
}