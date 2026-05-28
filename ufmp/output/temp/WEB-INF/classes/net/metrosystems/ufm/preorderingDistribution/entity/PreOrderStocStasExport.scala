package net.metrosystems.ufm.preorderingDistribution.entity

import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.suppliercommunication.entity.SCGlue
import net.metrosystems.ufm.suppliercommunication.handlers.SCOperationHandlerExport
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.stockassignment.entity.StockAssignSelectedEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignmentArticleGlue
import net.metrosystems.ufm.stockassignment.entity.StockAssignArtDcStGlue
import net.metrosystems.ufm.stockassignment.entity.StockAssignExportGlue
import net.metrosystems.ufm.stockassignment.entity.StockAssignExportCheckGlue
import java.text.SimpleDateFormat
import scala.collection.mutable.HashMap
import java.sql.Connection
import java.sql.CallableStatement
import java.sql.ResultSet
import java.sql.SQLException
import net.metrosystems.ufm.preorderingDistribution.PreOrderingDistScreen
import org.apache.wicket.ajax.AjaxRequestTarget

@serializable
class PreOrderStocStasExport(ms:PreOrderingDistScreen) {
  
   var exportGlue: PreOrderExportGlue = null
  def getPreOrdExportGlue(): PreOrderExportGlue = {
    if (exportGlue == null) exportGlue = new PreOrderExportGlue()
    exportGlue
  }
  
  
  def preOrderExportCentralStock(preOrdExportEntity:PreOrderExportEntity,target: AjaxRequestTarget){
     try {
      log.info("PRE_ORDER: STAS Export clicked"); val startTime = DateUtil.getLogTime
      val awq = false
      val swq = false
      val qg = ""
     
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
      
      val deliveryDate = new SimpleDateFormat("dd.MM.yyyy").format(preOrdExportEntity.delDate)
      date = preOrdExportEntity.corrDcDelDay
      val delDayDC = if (date != null) Some(date) else None

      var filterEty = StockAssignSelectedEntity(preOrdExportEntity.proId.toInt, preOrdExportEntity.proName, preOrdExportEntity.puar, preOrdExportEntity.ordDate,
        deliveryDate, 1.toString, awqBoolean, swqBoolean, qtyGap, sgNo, artNo, subSysNo, "", artDesc, remStkCriteria, selDc, delDayDC)
      val userId = "PRE_ORDER" //To set the logged in user id
      filterEty.loggedInUserID_=(userId) //To set the logged in user id
      filterEty.excludeExpArticles = true
      filterEty.projetVlXdId_=(artGlue.getProjectVlXdId(preOrdExportEntity.proId.toInt))
      
       doSTASExport(filterEty,target)
     }catch { case e: Exception => { log.error("PRE_ORDER Stock Distribution Export failed, reason:", e) } }
  }
  
  
   /**To perform the final Export  of the STAS project */
      def doSTASExport(filterEty: StockAssignSelectedEntity,target: AjaxRequestTarget) {
        var expStatus = false
        try{
        /*To get negative remStock articles for UFM-295
         * again call fairshare calculatiion for negative articles
         *  and save those articles */
         val saExpGlue = new StockAssignExportGlue()
          expStatus = saExpGlue.doExportPreOrder(filterEty,RootAppConstants.PRED_TYP)
          if (expStatus) {
            
            log.info("PRE_ORDER STAS Project:" + filterEty.projektID + " for order Day:" + filterEty.orderDay + " and Del Day:" + filterEty.deliveryDaySID + " for CotTime:" + filterEty.cutOffTime + " is exported successfully")
           
          }
         else {
          
          val recInfo = " Project " + filterEty.projektID + " order date:" + filterEty.orderDay + " del Date:" + filterEty.deliveryDaySID + " cutoff:" + filterEty.cutOffTime + "is failed" 
          exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_AUTOEXPORT, recInfo, RootAppConstants.PRIORITY_ERROR, null)
         // log.error("Export is not possible. Distribution Quantity > GR Quantity for the Articles:" )
        }
      
   } catch { case e: Exception => { log.error("PRE_ORDER Stock Distribution Export failed, reason:", e) } }
   }
    
  
}