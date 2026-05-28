package net.metrosystems.ufm.orderimport.entity

import java.sql.PreparedStatement
import java.sql.SQLException
import java.util.Date
import scala.annotation.migration
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.orderimport.OIScreen
import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
import net.metrosystems.ufm.suppliercommunication.entity.SCGlue
import net.metrosystems.ufm.suppliercommunication.handlers.SCOperationHandlerExport
import scala.collection.mutable.HashMap
import java.sql.Connection
import java.sql.CallableStatement

/**
 * @author phaneendra.pappu
 */
@serializable
class OIFileUploadExportHandler(ms: OIScreen) {

  def doExportOrders(ordType: String, ordDay: Date, delDay: Date, suppNo: Int, sid: Int, ordList: List[Long], puar: Int,projId:Long=0L,dcDeldate:Date=null): (Int, ListBuffer[String]) = {
    var res = (0, ListBuffer[String]())
    try {
      log.info("FILE UPLOAD EXPORT  started at " + DateUtil.dateTimewithSecsFormat.format(new Date()))

      res = callSupplierComm(ordType, ordDay, delDay, ordList, puar, RootAppConstants.SEND_ORDER_MODE, sid, suppNo,projId=projId,dcDeldate=dcDeldate)

      log.info("FILE UPLOAD EXPORT ended at " + DateUtil.dateTimewithSecsFormat.format(new Date()))

    } catch {
      case e: Exception => {
        log.error("FILE UPLOAD EXPORT failed for ", e)
      }
    }
    res
  }

  def callSupplierComm(ordType: String, ordDate: Date, delDate: Date, ordNums: List[Long], puar: Int, mode: String, strHierLfd: Int = 0, suppNo: Int = 0, isSplitAllowed: Boolean = false, isResendOnly: Boolean = false,projId:Long=0L,dcDeldate:Date=null): (Int, ListBuffer[String]) = {
    log.debug("callSupplierComm from FileUploadExport on " + mode)
    var res = (0, ListBuffer[String]())
try{
    var submitParameters: PageParameters = new PageParameters   
    var res1 = (0, ListBuffer[String]())
    val dtFmt = RootApp.dateFormat
    val orders = new StringBuffer()
    val messages = ListBuffer[String]()
    var msg= ListBuffer[String]()
    val message:String=""

    ordNums.foreach(ele =>
      {
        orders.append(ele).append(",")
      })

    if (orders != null && orders.length() > 0) { orders.deleteCharAt(orders.lastIndexOf(",")) }

    ordType match {
      case RootAppConstants.RUSH_TYP => {submitParameters.set("paramView", RootAppConstants.FILE_UPLOAD_RUSH_ORDER)
        submitParameters.set("paramProjId", projId)
        
        if(dcDeldate !=null)
                submitParameters.set("paramDCDeldate",  dtFmt.format(dcDeldate))
                else 
                   submitParameters.set("paramDCDeldate",  "")
                  
        
      }
      case RootAppConstants.STOC_TYP =>
        {
          submitParameters.set("paramView", RootAppConstants.FILE_UPLOAD_STOC_ORDER)
        }
      case RootAppConstants.DSD_TYP =>
        {
          val (sid, sidName) = getStoreDetails(strHierLfd, ordDate)
          submitParameters.set("paramView", RootAppConstants.FILE_UPLOAD_DSD_ORDER)
          submitParameters.set("paramStoreHierNo", strHierLfd)
          submitParameters.set("paramSid", sid)
          submitParameters.set("paramSidName", sidName)
          submitParameters.set("paramSupNo", suppNo)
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
    log.info("Submit parameters for FileUpload Export for" + ordType + "  submitParameters")
    val scFilterEnty = prepareEntity(submitParameters)
    if (scFilterEnty != null) {
      val scObj = new SCGlue(scFilterEnty)
      val scOpHandler = new SCOperationHandlerExport(scFilterEnty, ms.rootSession)
      val scEntityList = scObj.findOrderingCommunicationData()
      val noCommSel=scEntityList.filterNot{ ele => (ele.isEdiCheck||ele.isEmailCheck||ele.isFaxCheck||ele.isPdfCheck) }
      if(!noCommSel.isEmpty){
        val subject=ms.getKeyVal("see_attachment_doc_No_Comm")
        val eMailAddress=scObj.getEmail4AutoExport(scFilterEnty.puar)
        val toName=scObj.getEmail4AutoExport(scFilterEnty.puar)
        val from=RootApp.autoExpStasFromMailID
       val message=ms.getKeyVal("see_attachment_doc_No_Comm_Supp")+noCommSel.head.supNo.toString+ms.getKeyVal("see_attachment_doc_No_Comm_Supp_ord")+noCommSel.head.ordNo
        //val message=ms.getKeyValue("see_attachment_doc_No_Comm_Supp",HashMap().+=("supNo" ->noCommSel.head.supNo.toString,"ordNo"->noCommSel.head.ordNo))    
      scObj.sendMailWithOutAttachment(subject, eMailAddress, toName, from, message,  new HashMap[String, HashMap[String, String]]())
       msg=noCommSel.map { ele => (ms.getKeyVal("see_attachment_doc_No_Comm_Supp")+ele.supNo +ms.getKeyVal("see_attachment_doc_No_Comm_Supp_ord")+ele.ordNo)}        
      }      
      if (!scEntityList.isEmpty) {
         res1= scOpHandler.doSendOrderMessageToSuppliers(scEntityList)
      }
    }
    res=(res1._1,res1._2.++(msg))
}catch {
      case e: Exception => {
        log.error("call supplier communication loading process failed:", e)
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

  def getStoreDetails(strHierLfd: Int, ordDay: Date): (Int, String) = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var sid: Int = 0
    var sidName = ""
    try {
      log.debug(" qry4Storedetails => " + qry4Storedetails)
      pstmt = con.prepareStatement(qry4Storedetails)
      pstmt.setInt(1, strHierLfd)
      pstmt.setDate(2, DateUtil.toSqlDate(ordDay))
      rs = pstmt.executeQuery()
      while (rs.next) {
        sid = rs.getInt("sid")
        sidName = rs.getString("st_name")
      }
    } catch {
      case sqlEx: SQLException => log.error("sql exception occured  while executing getStoredetails", sqlEx)
      case e: Exception        => log.error("error in executing the getStore details", e)
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close
      if (con != null) con.close()
    }
    (sid, sidName)
  }
  
    /**
   * This method will  update zb_bkz_verteilung.status_export_mdls,zb_bkz_verteilung.status_export_store to EPR for the export trigger
   */
  def doSetEPR4Export(orders:ListBuffer[(Long, Long, Int)] ): Int = {
    var con :Connection=null 
    var result = 0
    var pstmt: PreparedStatement = null 
    try {
     val updList = orders
     con=RootApp.datasource.getConnection
     pstmt = con.prepareStatement(qry2UpdEPR)
      updList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" doSetEPR4Export() => qry2UpdEPR : " + qry2UpdEPR)
          updList.foreach(Ele => {
            /* To set the auditing fields */
            pstmt.setString(1, ms.getLoggedInUserID())
            pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*where clause*/
            pstmt.setLong(3, Ele._1) // tid
            pstmt.setLong(4, Ele._2) // tid_lief
            pstmt.setInt(5, Ele._3) // projektartikel_xd_id
            pstmt.addBatch()
          }) // end of article loop
          pstmt.executeBatch()
          log.debug(" OIFileUploadExportHandler() =>   doSetEPR4Export() article update  successfully done .. for orders[ " + orders + "]")
        } // end of case false
      } // end of match 
    } catch {
      case sqlE: SQLException => {
        log.error("OIFileUploadExportHandler() =>   doSetEPR4Export() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OIFileUploadExportHandler() =>  doSetEPR4Export() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if(con!=null)con.close()

    } //end of try
    result
  } // end of  doSetEPR4Export    
  
   /* check MDLS/STORE record existence in  zb_t_export_steuerung_xd table for the export triggering */
  def isRecExistInSteuerung(dcNo:Int,delday:Date,expType: Int, con: Connection): Boolean = {
    var blnExists = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" qry2CheckRecInSteuerung=> " + qry2CheckRecInSteuerung)
      pstmt = con.prepareStatement(qry2CheckRecInSteuerung)
      pstmt.setInt(1, expType)
      pstmt.setInt(2, RootApp.vl_HierLfd)
      pstmt.setInt(3,ms.yellowPanel.vPuar.toInt)
      pstmt.setInt(4, dcNo)
      
      pstmt.setDate(5, DateUtil.getCurrentDate())
      pstmt.setDate(6, DateUtil.toSqlDate(delday))
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        val cnt = rs.getLong("cnt")
        blnExists = if (cnt == 0) false else true

      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" OIFileUploadExportHandler() => isMDLSRecExistInSteuerung ()      failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OIFileUploadExportHandler() =>  isMDLSRecExistInSteuerung ()     failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    blnExists
  } //end of isMDLSRecExistInSteuerung  
  
  def doExport(con: Connection): String = {
    log.info("Start: PRED Order Export clicked");
    try {
      val result = exportPredOrders(con)
      log.debug("PRED Order doExport() result:" + result)
      result
    } catch {
      case e: Exception => {
        log.debug("  OIFileUploadExportHandler() => doExport() for PRED Orders export failed " ,e)
        throw e
      }
    }
  } //end of doExport
  /**
   * Performs export functionality
   */
  def exportPredOrders(con: Connection): String = {
    var stmt: CallableStatement = null

    /** Get the In Memory Article Information */
    try {
      log.debug("Start exportPredOrders ...")

      stmt = con.prepareCall("{? = call ZB150K01.export_105_rush_pred(?,trunc(?))}")    //
      log.debug(" exportPredOrders: procedure  { ? = call ZB150K01.export_105_rush_pred(?,?)} ")
      log.debug("Export a PRED order with Order day : " + DateUtil.toSqlDate())
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      //set Input parameters
      stmt.setString(2, PRED_TYP)
      stmt.setDate(3, DateUtil.toSqlDate())
      // Execute the procedure call 
      stmt.execute();

      val msg = stmt.getString(1)
      msg
    } catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    } //end of finally
  } //end of exportPredOrders
  
  
  /**
   * This method will insert  record into zb_t_export_steuerung_xd table with exp_type values 10 and 11
   */
  def doIns2Steuerung(dcNo:Int,delday:Date): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val expTypeMDLS = 10
    val expTypeStore = 11
    var con:Connection=null
    try {    
  con = RootApp.datasource.getConnection
      pstmt = con.prepareStatement(qry2In2Steuerung)
      log.debug(" doIns2Steuerung()=> qry2In2Steuerung : " + qry2In2Steuerung)    
      val result = doExport(con)
      if (result == null) {
        log.debug(" OIFileUploadExportHandler() => PRED Orders Exported successfully ")
      }
      if (!isRecExistInSteuerung(dcNo,delday, expTypeStore, con)) {
        pstmt.setInt(1, expTypeStore) //EXP_TYP 11 for STORE
        pstmt.setDate(2, DateUtil.getCurrentDate()) //BESTELL_DAT
        pstmt.setDate(3, DateUtil.toSqlDate(delday)) // LIEFER_DAT
        pstmt.setInt(4, RootApp.vl_HierLfd) //VL_HIER_LFD
        /* To set the maintenance fields */
        pstmt.setString(5, ms.getLoggedInUserID()) //ERST_PERS_NR
        pstmt.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
        pstmt.setString(7, ms.getLoggedInUserID()) //AEND_PERS_NR
        pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT        
        pstmt.setInt(9, ms.yellowPanel.vPuar.toInt) // EKSG
        pstmt.setInt(10, dcNo) // LAGER_LIEF_NR
        pstmt.execute()
      }
      log.debug(" OIFileUploadExportHandler() => record added into zb_t_export_steuerung_xd   successfully done ")

    } catch {
      case sqlE: SQLException => {
        log.error("OIFileUploadExportHandler() => doIns2Steuerung() SQL operation is failed:" ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("OIFileUploadExportHandler() =>  doIns2Steuerung() operation is failed:" ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if(con!=null)con.close()
    } //end of try
    result
  } // end of  doIns2Steuerung  

  //// SQL QUERIES //////////
  val qry4Storedetails = """
        select  bkz as sid ,bname as st_name from rt_bkz2 where hier_lfd=? and trunc(?)  BETWEEN GUELTIG_AB AND GUELTIG_BIS 
    """

  /* query to update status  fields to EPR for the export trigger, @tobedone */
  val qry2UpdEPR = """ 
             update    zb_bkz_verteilung zbv 
                set zbv.status_export_mdls = '""" + STATUS_EPR + """'
                                 ,zbv.status_export_store  = '""" + STATUS_EPR + """'
                                 ,zbv.aend_pers_nr  = ?
                                 ,zbv.letz_aend_dat = ?
                        where 1                 = 1 
              and zbv.status_export_mdls      = '""" + STATUS_NEW + """'
            and zbv.status_export_store     = '""" + STATUS_NEW + """'
            and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
            and  zbv.tid                    = ?
                    and  zbv.tid_lief               = ?
                        and  zbv.projektartikel_xd_id   = ?
        """

   var qry2CheckRecInSteuerung = """
                  select count(*)  as cnt 
              from zb_t_export_steuerung_xd
              where 1=1 
              and status             = 1            
              and exp_typ        = ?
                and vl_hier_lfd        = ?
                and eksg               = ?
                            and lager_lief_nr      = ?    
                and trunc(bestell_dat) = ?
              and trunc(liefer_dat)  = ?
    """
/*Insert query -- inserting stock distribution data into table 'ZB_T_EXPORT_STEUERUNG_XD'*/
  var qry2In2Steuerung = """
    insert into ZB_T_EXPORT_STEUERUNG_XD(
                T_EXPORT_STEUERUNG_XD_ID,   -- NUMBER(19,0) NOT NULL ENABLE,
                  EXP_TYP,                      -- NUMBER(2,0) NOT NULL ENABLE,
                  PROJECT_XD_ID,                -- NUMBER(19,0) NOT NULL ENABLE,
                  BESTELL_DAT,          -- DATE NOT NULL ENABLE,
                LIEFER_DAT,           -- DATE NOT NULL ENABLE,
                VL_HIER_LFD,                -- NUMBER(7,0) NOT NULL ENABLE,
                ERSTE_ZWEITE_LIEF_KZ,       -- NUMBER(1,0) NOT NULL ENABLE,
                MARKT_HIER_LFD,             -- NUMBER(7,0),
                STATUS,                     -- NUMBER(1,0) NOT NULL ENABLE,
                ERST_PERS_NR,               -- VARCHAR2(12 CHAR) NOT NULL ENABLE,
                ERST_DAT,           -- DATE NOT NULL ENABLE,
                AEND_PERS_NR,         -- VARCHAR2(12 CHAR) NOT NULL ENABLE,
                LETZ_AEND_DAT,          -- DATE NOT NULL ENABLE,
                EKSG,               -- NUMBER(3,0) DEFAULT 0 NOT NULL ENABLE,
                LIEF_NR,            -- NUMBER(5,0) DEFAULT 0 NOT NULL ENABLE,
                LAGER_LIEF_NR,          -- NUMBER(5,0) DEFAULT 0 NOT NULL ENABLE,
                EXP_NR                  -- NUMBER(10,0),                                                               
          ) values(
             HB6_SEQ01.nextval
              ,?            --10/11 MDLS/Store    1
              ,0            -- PROJECT_XD_ID    2
              ,trunc(?)            -- BESTELL_DAT      3
              ,?            -- LIEFER_DAT     4
              ,?            -- VL_HIER_LFD      5
              ,0            -- ERSTE_ZWEITE_LIEF_KZ 6
              ,null         -- MARKT_HIER_LFD   
              ,1            -- STATUS  (1)      7
              ,?            -- ERST_PERS_NR     8
              ,?            -- ERST_DAT       9
              ,?            -- AEND_PERS_NR     10
              ,?            -- LETZ_AEND_DAT    11
              ,?            -- EKSG         12
              ,0            -- LIEF_NR        13
              ,?            -- LAGER_LIEF_NR    14
              ,null         -- EXP_NR       
              )         
    """
}
    
