package net.metrosystems.ufm.common.webservice.fileuploadservice

import java.util.Date
import java.math.BigDecimal
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.suppliercommunication.entity.OrderEntity
import scala.collection.JavaConversions.asJavaList
import java.sql.{ Connection, PreparedStatement, CallableStatement, ResultSet, SQLException }
import java.math.BigInteger
import java.text.SimpleDateFormat
import java.sql.Statement
import net.metrosystems.ufm.common.webservice.vto.CheckValidDate
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.suppliercommunication.entity.OrderEntity
import net.metrosystems.ufm.orderimport.OIErrors
import org.apache.wicket.model.ResourceModel
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.base.web.session.RootSession

class FileuploadServiceGlue {
  val WS_USER:String=RootAppConstants.FUSERVICE
   var oiREADGlue:FileuploadOIReadGlue = null
   var oicudglue:FileuploadOICUDGlue =null
   var oiValidation:FileuploadOIValidation =null
   var flag = false
  

   
  def getOrderInfoDetails(orders: List[FileuploadInfoJson]): FileuploadServiceResponseEntity = {
    var con: Connection = null
   
    val assrtLi: List[AssortmentEntity] = RootApp.userAssortmentsFileupload
    val MoqPermap=RootApp.moqPercmap(assrtLi)
    val FileuploadResponseAllEnty = new FileuploadServiceResponseEntity()
    val responseList = ListBuffer[FileuploadServiceResponseEntity]()
    val errormessageEnty = new FileuploaderrorInfoJson()

    try {
      con = RootApp.datasource.getConnection
      con.setAutoCommit(false)
      val execId = getOIReadGlue(null).getExecId()
      var lbIOE = ListBuffer[FileuploadOIEntity]()
      var lbIOE1 = ListBuffer[FileuploadOIEntity]()
      var lbIOEtemp = ListBuffer[FileuploadOIEntity]()
      var errorflag = false
      var success = false
      var fileinsertionflag = false
      var fileinsertionflagtemp = false
      var isValidData = true
      var isExceptionFree = false
      orders.foreach { orderEntity => 
      if(orderEntity.getProcessType=="" || orderEntity.getArtNumber=="" || orderEntity.getVarNr=="" || orderEntity.getGebiNr=="" || orderEntity.getSid=="" || orderEntity.getDeliveryDayStore==""  || orderEntity.getQuantity==0){
        isValidData = false
        if(!fileinsertionflagtemp){
          val filterEntityy=FileuploadOIFilterEntity(0,DateUtil.today)
            val insFileStatus = getOICUDGlue(filterEntityy).insFileLoandInfo(execId,RootAppConstants.FUSERVICE,WS_USER)
            getOICUDGlue(filterEntityy).updateFileLoandInfo(execId,RootAppConstants.STATUS_TERMINATE)
            fileinsertionflagtemp = true
            }
      }  
      }
      if(isValidData){
      orders.foreach { orderEntity =>
        val FileuploadResponseEnty = new FileuploadServiceResponseEntity()
        val FileuploadErrorEnty =new FileuploaderrormessageJson()
        val currendate = DateUtil.today
        var errorString = ""
        success = false
        try {
          if(!isExceptionFree){
          val list = List(6)
       
        val hier_lfd = getHierlfd(con,orderEntity.getSid.toInt)
        val puar = getFilterEntity(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val project_xd_id= getProjectId(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val filterEntity = FileuploadOIFilterEntity(puar,currendate)
        val oie = FileuploadOIEntity(filterEntity.puar, "", filterEntity.loadedDate,
            orderEntity.getArtNumber.toInt, orderEntity.getVarNr.toInt, orderEntity.getGebiNr.toInt,
            orderEntity.getSid.toInt, orderEntity.getQuantity.toFloat, None,
            strToDate(orderEntity.getDeliveryDayStore).get,
            orderEntity.getRemarks, "STATUS_OPE", -1, WS_USER)
            oie.processType = (orderEntity.getProcessType.toInt)
            oie.projID = (project_xd_id)
            oie.hier_lfd = (hier_lfd)
            lbIOE1.append(oie)
            var lbIOEtempListt = ListBuffer[FileuploadOIEntity]()
            lbIOEtempListt.append(oie)
            
            val FileuploadValidation = new FileuploadOIValidation(filterEntity)
            val Validate = getFileuploadValidation(filterEntity).doValidation(lbIOEtempListt,filterEntity) 
       
          }
              
          
        } catch {
          case e: Exception => {
            isExceptionFree = true
            FileuploadResponseEnty.setMessage("FU Service process is failed due to wrong format of data.Please correct it and upload the service again!")
            FileuploadResponseEnty.setTimestamp(currendate.toString)
            val errorList = getOIReadGlue(null).getErrInfo(lbIOE,execId)
            FileuploadErrorEnty.setMessage("FU Service process is failed due to wrong format of data.Please correct it and upload the service again!")
            FileuploadResponseAllEnty.setErrors(asJavaList(errorList))
            responseList.+=(FileuploadResponseEnty)
           log.error("Error in getOrderInfoDetails "+e)

          }
        }
      }// end of Order Loop
      }
      if(isValidData && isExceptionFree){
            val filterEntityy=FileuploadOIFilterEntity(0,new Date())
            val insFileStatus = getOICUDGlue(filterEntityy).insFileLoandInfo(execId,RootAppConstants.FUSERVICE,WS_USER)
            getOICUDGlue(filterEntityy).updateFileLoandInfo(execId,RootAppConstants.STATUS_TERMINATE)
      }
      if(isValidData && !isExceptionFree){
      orders.foreach { orderEntity =>
        val FileuploadResponseEnty = new FileuploadServiceResponseEntity()
        val currendate = DateUtil.today
        var errorString = ""
        success = false
        try {
          val list = List(6)
        
        val hier_lfd = getHierlfd(con,orderEntity.getSid.toInt)
        val puar = getFilterEntity(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val project_xd_id= getProjectId(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val filterEntity = FileuploadOIFilterEntity(puar,currendate)
        val oie = FileuploadOIEntity(filterEntity.puar, "", filterEntity.loadedDate,
            orderEntity.getArtNumber.toInt, orderEntity.getVarNr.toInt, orderEntity.getGebiNr.toInt,
            orderEntity.getSid.toInt, orderEntity.getQuantity.toFloat, None,
            strToDate(orderEntity.getDeliveryDayStore).get,
            orderEntity.getRemarks, "STATUS_OPE", -1, WS_USER)
            oie.processType = (orderEntity.getProcessType.toInt)
            oie.projID = (project_xd_id)
            oie.hier_lfd = (hier_lfd)
            lbIOE.append(oie)
            var lbIOEtempList = ListBuffer[FileuploadOIEntity]()
            lbIOEtempList.append(oie)
            if(!fileinsertionflag){
            val insFileStatus = getOICUDGlue(filterEntity).insFileLoandInfo(execId,RootAppConstants.FUSERVICE,WS_USER)
            fileinsertionflag = true
            }
            val FileuploadValidation = new FileuploadOIValidation(filterEntity)
            val Validate = getFileuploadValidation(filterEntity).doValidation(lbIOEtempList,filterEntity)
            val liErrArts = Validate.filter(_.liErrorCode.nonEmpty)
            val isSuccess = if (liErrArts.nonEmpty) false else true
        
            
            if(isSuccess && isExceptionFree==false){
              success = isSuccess
              getOICUDGlue(filterEntity).processQtyDist(execId, lbIOEtempList,MoqPermap)
              FileuploadResponseAllEnty.setTimestamp(new Date().toString)
              FileuploadResponseAllEnty.setMessage("Records have been updated successfully")
              val errorList = getOIReadGlue(null).getErrInfo(lbIOE,execId)
              FileuploadResponseAllEnty.setErrors(asJavaList(errorList))
            }
            else{
                errorflag = true    
            }
            
       
                  con.commit()
                  responseList.+=(FileuploadResponseEnty)
              
          
        } catch {
          case e: Exception => {
            isExceptionFree = true
            FileuploadResponseEnty.setMessage("FU Service process is failed due to wrong format of data.Please correct it and upload the service again!")
            FileuploadResponseEnty.setTimestamp(currendate.toString)
            val errorList = getOIReadGlue(null).getErrInfo(lbIOE,execId)
            FileuploadResponseAllEnty.setErrors(asJavaList(errorList))
            responseList.+=(FileuploadResponseEnty)
            success = false
           log.error("Error in getOrderInfoDetails "+e)

          }
        }
      }// end of Order Loop
      }
      else{
             
            FileuploadResponseAllEnty.setMessage("FU Service process is failed")
            FileuploadResponseAllEnty.setTimestamp(new Date().toString)
            //val errorList = getOIReadGlue(null).getErrInfo(lbIOE,execId)
            val errorList = new ListBuffer[FileuploaderrorInfoJson]()
            val lbErrCodes = new ListBuffer[FileuploaderrormessageJson]
            val error = new FileuploaderrormessageJson("","FU Service process is failed due to wrong format of data.Please correct it and upload the service again!")
            lbErrCodes+=(error)
            val artupdate = new FileuploaderrorInfoJson()
            artupdate.setErrormessage(asJavaList(lbErrCodes))
             errorList += (artupdate)
            FileuploadResponseAllEnty.setErrors(asJavaList(errorList))
      }
      
 
      if(errorflag){
        getOICUDGlue(null).updateFileLoandInfo(execId,RootAppConstants.STATUS_ERR)
        lbIOE.appendAll(lbIOEtemp)
        getOICUDGlue(null).insErrInfo(execId, lbIOE.filter { ele => !ele.liErrorCode.isEmpty })
        val errorList = getOIReadGlue(null).getErrInfo(lbIOE,execId)
        val codeNMessageSetting = new ListBuffer[FileuploaderrormessageJson]()
         FileuploadResponseAllEnty.setTimestamp(new Date().toString)
         FileuploadResponseAllEnty.setMessage("Found errors while uploading")
         FileuploadResponseAllEnty.setErrors(asJavaList(errorList))
      }
      if(success && !errorflag){
        getOICUDGlue(null).updateFileLoandInfo(execId,RootAppConstants.STATUS_DONE)
      }
      
     
      con.commit()
         
    } catch {
      case sqlE: SQLException =>
        log.error("  failed:", sqlE);
      case e: Exception => log.error("  failed:", e);
    } finally {
      if (con != null) con.close()
    }
    FileuploadResponseAllEnty
  }
  
  def getOrderInfoDetailsForomStockQtyDistCurrent(orders: List[FileuploadInfoJson]): FileuploadServiceResponseEntity = {
    var con: Connection = null
   
    val assrtLi: List[AssortmentEntity] = RootApp.userAssortmentsFileupload
    val MoqPermap=RootApp.moqPercmap(assrtLi)
    val FileuploadResponseAllEnty = new FileuploadServiceResponseEntity()
    val responseList = ListBuffer[FileuploadServiceResponseEntity]()
    val errormessageEnty = new FileuploaderrorInfoJson()
    try {
      con = RootApp.datasource.getConnection
      con.setAutoCommit(false)
      val execId = getOIReadGlue(null).getExecId()
      var lbIOE = ListBuffer[FileuploadOIEntity]()
      var lbIOE1 = ListBuffer[FileuploadOIEntity]()
      var lbIOEtemp = ListBuffer[FileuploadOIEntity]()
      var errorflag = false
      var success = false
      var fileinsertionflag = false
      var fileinsertionflagtemp = false
      var isValidData = true
      var isExceptionFree = false
      orders.foreach { orderEntity => 
      if(orderEntity.getProcessType=="" || orderEntity.getArtNumber=="" || orderEntity.getVarNr=="" || orderEntity.getGebiNr=="" || orderEntity.getSid=="" || orderEntity.getDeliveryDayStore==""  || orderEntity.getQuantity==0){
        isValidData = false
        if(!fileinsertionflagtemp){
          val filterEntityy=FileuploadOIFilterEntity(0,DateUtil.today)
            val insFileStatus = getOICUDGlue(filterEntityy).insFileLoandInfo(execId,RootAppConstants.FUSERVICE,WS_USER)
            getOICUDGlue(filterEntityy).updateFileLoandInfo(execId,RootAppConstants.STATUS_TERMINATE)
            fileinsertionflagtemp = true
            }
      }  
      }
      if(isValidData){
      orders.foreach { orderEntity =>
        val FileuploadResponseEnty = new FileuploadServiceResponseEntity()
        val FileuploadErrorEnty =new FileuploaderrormessageJson()
        val currendate = DateUtil.today
        var errorString = ""
        success = false
        try {
          if(!isExceptionFree){
          val list = List(6)
       
        val hier_lfd = getHierlfd(con,orderEntity.getSid.toInt)
        val puar = getFilterEntity(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val project_xd_id= getProjectId(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val projectArtikelXdId = getprojektartikelId(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val dcNr = getDcNr(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        //val asortType = getAssortType(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val filterEntity = FileuploadOIFilterEntity(puar,currendate)
        val oie = FileuploadOIEntity(filterEntity.puar, "", filterEntity.loadedDate,
            orderEntity.getArtNumber.toInt, orderEntity.getVarNr.toInt, orderEntity.getGebiNr.toInt,
            orderEntity.getSid.toInt, orderEntity.getQuantity.toFloat, None,
            strToDate(orderEntity.getDeliveryDayStore).get,
            orderEntity.getRemarks, "STATUS_OPE", -1, WS_USER)
            oie.processType = (orderEntity.getProcessType.toInt)
            oie.projID = (project_xd_id)
            oie.hier_lfd = (hier_lfd)
            oie.projektartikelId = (projectArtikelXdId)
            oie.dcNr = (dcNr)
            oie.assortType = (-1)
            lbIOE1.append(oie)
            var lbIOEtempListt = ListBuffer[FileuploadOIEntity]()
            lbIOEtempListt.append(oie)
            
            val FileuploadValidation = new FileuploadOIValidation(filterEntity)
            val Validate = getFileuploadValidation(filterEntity).doValidation(lbIOEtempListt,filterEntity) 
       
          }
              
          
        } catch {
          case e: Exception => {
            isExceptionFree = true
            FileuploadResponseEnty.setMessage("FU Service process is failed due to wrong format of data.Please correct it and upload the service again!")
            FileuploadResponseEnty.setTimestamp(currendate.toString)
            val errorList = getOIReadGlue(null).getErrInfo(lbIOE,execId)
            FileuploadErrorEnty.setMessage("FU Service process is failed due to wrong format of data.Please correct it and upload the service again!")
            FileuploadResponseAllEnty.setErrors(asJavaList(errorList))
            responseList.+=(FileuploadResponseEnty)
           log.error("Error in getOrderInfoDetails "+e)

          }
        }
      }// end of Order Loop
      }
      if(isValidData && isExceptionFree){
            val filterEntityy=FileuploadOIFilterEntity(0,new Date())
            val insFileStatus = getOICUDGlue(filterEntityy).insFileLoandInfo(execId,RootAppConstants.FUSERVICE,WS_USER)
            getOICUDGlue(filterEntityy).updateFileLoandInfo(execId,RootAppConstants.STATUS_TERMINATE)
      }
      if(isValidData && !isExceptionFree){
      orders.foreach { orderEntity =>
        val FileuploadResponseEnty = new FileuploadServiceResponseEntity()
        val currendate = DateUtil.today
        var errorString = ""
        success = false
        try {
          val list = List(6)
        
        val hier_lfd = getHierlfd(con,orderEntity.getSid.toInt)
        val puar = getFilterEntity(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val project_xd_id= getProjectId(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val projectArtikelXdId = getprojektartikelId(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val dcNr = getDcNr(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        //val asortType = getAssortType(con,orderEntity.getArtNumber.toInt,orderEntity.getVarNr.toInt,orderEntity.getGebiNr.toInt,hier_lfd)
        val filterEntity = FileuploadOIFilterEntity(puar,currendate)
        val oie = FileuploadOIEntity(filterEntity.puar, "", filterEntity.loadedDate,
            orderEntity.getArtNumber.toInt, orderEntity.getVarNr.toInt, orderEntity.getGebiNr.toInt,
            orderEntity.getSid.toInt, orderEntity.getQuantity.toFloat, None,
            strToDate(orderEntity.getDeliveryDayStore).get,
            orderEntity.getRemarks, "STATUS_OPE", -1, WS_USER)
            oie.processType = (orderEntity.getProcessType.toInt)
            oie.projID = (project_xd_id)
            oie.hier_lfd = (hier_lfd)
            oie.projektartikelId = (projectArtikelXdId)
            oie.dcNr = (dcNr)
            oie.assortType = (-1)
            lbIOE.append(oie)
            var lbIOEtempList = ListBuffer[FileuploadOIEntity]()
            lbIOEtempList.append(oie)
            if(!fileinsertionflag){
            val insFileStatus = getOICUDGlue(filterEntity).insFileLoandInfo(execId,RootAppConstants.FUSERVICE,WS_USER)
            fileinsertionflag = true
            }
            val FileuploadValidation = new FileuploadOIValidation(filterEntity)
            val Validate = getFileuploadValidation(filterEntity).doValidation(lbIOEtempList,filterEntity)
            val liErrArts = Validate.filter(_.liErrorCode.nonEmpty)
            val isSuccess = if (liErrArts.nonEmpty) false else true
        
            
            if(isSuccess && isExceptionFree==false){
              success = isSuccess
              getOICUDGlue(filterEntity).processQtyDist(execId, lbIOEtempList,MoqPermap)
              getOICUDGlue(filterEntity).updateFileLoandInfo(execId,RootAppConstants.STATUS_DONE)
              getOICUDGlue(filterEntity).doSendOrderFunc(execId,puar)
              val errorList = getOIReadGlue(null).getErrInfo(lbIOE,execId)
              if(errorList.size>0 || lbIOE.filter { ele => !ele.liErrorCode.isEmpty }.size>0){
                errorflag = true
              }
              else{
              FileuploadResponseAllEnty.setTimestamp(new Date().toString)
              FileuploadResponseAllEnty.setMessage("Records have been updated and exported successfully")
              FileuploadResponseAllEnty.setErrors(asJavaList(errorList))
              }
            }
            else{
                errorflag = true    
            }
            
       
                  con.commit()
                  responseList.+=(FileuploadResponseEnty)
              
          
        } catch {
          case e: Exception => {
            isExceptionFree = true
            FileuploadResponseEnty.setMessage("FU Service process is failed due to wrong format of data.Please correct it and upload the service again!")
            FileuploadResponseEnty.setTimestamp(currendate.toString)
            val errorList = getOIReadGlue(null).getErrInfo(lbIOE,execId)
            FileuploadResponseAllEnty.setErrors(asJavaList(errorList))
            responseList.+=(FileuploadResponseEnty)
            success = false
           log.error("Error in getOrderInfoDetails "+e)

          }
        }
      }// end of Order Loop
      }
      else{
             
            FileuploadResponseAllEnty.setMessage("FU Service process is failed")
            FileuploadResponseAllEnty.setTimestamp(new Date().toString)
            //val errorList = getOIReadGlue(null).getErrInfo(lbIOE,execId)
            val errorList = new ListBuffer[FileuploaderrorInfoJson]()
            val lbErrCodes = new ListBuffer[FileuploaderrormessageJson]
            val error = new FileuploaderrormessageJson("","FU Service process is failed due to wrong format of data.Please correct it and upload the service again!")
            lbErrCodes+=(error)
            val artupdate = new FileuploaderrorInfoJson()
            artupdate.setErrormessage(asJavaList(lbErrCodes))
             errorList += (artupdate)
            FileuploadResponseAllEnty.setErrors(asJavaList(errorList))
      }
      
 
      if(errorflag){
        getOICUDGlue(null).updateFileLoandInfo(execId,RootAppConstants.STATUS_ERR)
        lbIOE.appendAll(lbIOEtemp)
        getOICUDGlue(null).insErrInfo(execId, lbIOE.filter { ele => !ele.liErrorCode.isEmpty })
        val errorList = getOIReadGlue(null).getErrInfo(lbIOE,execId)
        val codeNMessageSetting = new ListBuffer[FileuploaderrormessageJson]()
         FileuploadResponseAllEnty.setTimestamp(new Date().toString)
         FileuploadResponseAllEnty.setMessage("Found errors while uploading")
         FileuploadResponseAllEnty.setErrors(asJavaList(errorList))
      }
      if(success && !errorflag){
        getOICUDGlue(null).updateFileLoandInfo(execId,RootAppConstants.STATUS_DONE)
      }
      
     
      con.commit()
         
    } catch {
      case sqlE: SQLException =>
        log.error("  failed:", sqlE);
      case e: Exception => log.error("  failed:", e);
    } finally {
      if (con != null) con.close()
    }
    FileuploadResponseAllEnty
  } 
 
  
  
  /**create Glue object with selected filter entity*/
  def getOIReadGlue(selFLEnty:FileuploadOIFilterEntity) = {
   if (oiREADGlue == null) oiREADGlue = new FileuploadOIReadGlue(Option(selFLEnty))
        oiREADGlue
        } //end of getOIReadGlue
  
  
  
  def getOICUDGlue(selFLEnty:FileuploadOIFilterEntity)={
    if (oicudglue == null) oicudglue = new FileuploadOICUDGlue(Option(selFLEnty))
    oicudglue
    
  }
  
  def getFileuploadValidation(selFLEnty:FileuploadOIFilterEntity)={
    if (oiValidation == null) oiValidation = new FileuploadOIValidation(selFLEnty)
    oiValidation
    
  }
  
  var oiFileUploadExportHandler: FileuploadOIFileUploadExportHandler = null
  def getOIFileUploadExportHandler(selFLEnty:FileuploadOIFilterEntity): FileuploadOIFileUploadExportHandler = {
    if (oiFileUploadExportHandler == null) oiFileUploadExportHandler = new FileuploadOIFileUploadExportHandler(selFLEnty)
    oiFileUploadExportHandler
  }
             
   val simpleDateFormat = new SimpleDateFormat("yyyyMMdd")
   simpleDateFormat.setLenient(false)
  def strToDate(str: String): Option[Date] = {
    try {
      Some(simpleDateFormat.parse(str))
    } catch {
      case e: Exception => None
    }
    Some(simpleDateFormat.parse(str))
  }
   
   def getFilterEntity(con: Connection,artNr:Int,varNr:Int,gebiNr:Int,sid:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var puar=0
    try {
      pStmt = con.prepareStatement(qryForGettingArtPuarDetails)
      log.info("qryForGettingArtPuarDetails :" + qryForGettingArtPuarDetails)
      pStmt.setInt(1,artNr)
      pStmt.setInt(2,varNr)
      pStmt.setInt(3,gebiNr)
      pStmt.setInt(4,sid)
      rs = pStmt.executeQuery()
      while (rs.next()) {
             
                 puar = rs.getInt("EKSG")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getFilterEntity:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getFilterEntity:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    puar
 }
   def getFilterEntityforStoc(con: Connection,artNr:Int,varNr:Int,gebiNr:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var puar=0
    try {
      pStmt = con.prepareStatement(qryForGettingArtPuarDetailsforStoc)
      log.info("qryForGettingArtPuarDetailsforStoc :" + qryForGettingArtPuarDetailsforStoc)
      pStmt.setInt(1,artNr)
      pStmt.setInt(2,varNr)
      pStmt.setInt(3,gebiNr)
      rs = pStmt.executeQuery()
      while (rs.next()) {
             
                 puar = rs.getInt("EKSG")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getFilterEntityforStoc:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getFilterEntityforStoc:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    puar
 }
   def getProjectIdforStoc(con: Connection,artNr:Int,varNr:Int,gebiNr:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var puar=0
    try {
      pStmt = con.prepareStatement(qryForGettingArtProjectDetailsforStoc)
      log.info("qryForGettingArtProjectDetailsforStoc :" + qryForGettingArtProjectDetailsforStoc)
      pStmt.setInt(1,artNr)
      pStmt.setInt(2,varNr)
      pStmt.setInt(3,gebiNr)
      rs = pStmt.executeQuery()
      while (rs.next()) {
             
                 puar = rs.getInt("PROJEKT_XD_ID")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getProjectIdforStoc:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getProjectIdforStoc:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    puar
 }
   
    def getProjectId(con: Connection,artNr:Int,varNr:Int,gebiNr:Int,sid:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var puar=0
    try {
      pStmt = con.prepareStatement(qryForGettingArtProjectDetails)
      log.info("qryForGettingArtProjectDetails :" + qryForGettingArtProjectDetails)
      pStmt.setInt(1,artNr)
      pStmt.setInt(2,varNr)
      pStmt.setInt(3,gebiNr)
      pStmt.setInt(4,sid)
      rs = pStmt.executeQuery()
      while (rs.next()) {
             
                 puar = rs.getInt("PROJEKT_XD_ID")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getProjectId:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getProjectId:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    puar
 }
   
   def getHierlfd(con: Connection,sid:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var hier_lfd=0
    try {
      pStmt = con.prepareStatement(qryforHierlfd)
      log.info("qryforHierlfd :" + qryforHierlfd)
      pStmt.setInt(1,sid)
      rs = pStmt.executeQuery()
      
      while (rs.next()) {
             
                 hier_lfd = rs.getInt("HIER_LFD")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getHierlfd:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getHierlfd:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    hier_lfd
 }
   
    def getprojektartikelId(con: Connection,artNr:Int,varNr:Int,gebiNr:Int,sid:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var puar=0
    try {
      pStmt = con.prepareStatement(qryForgetprojektartikelId)
      log.info("qryForgetprojektartikelId :" + qryForgetprojektartikelId)
      pStmt.setInt(1,artNr)
      pStmt.setInt(2,varNr)
      pStmt.setInt(3,gebiNr)
      pStmt.setInt(4,sid)
      rs = pStmt.executeQuery()
      while (rs.next()) {
             
                 puar = rs.getInt("projectartikelxdid")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getprojektartikelId:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getprojektartikelId:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    puar
 }
   
   def getDcNr(con: Connection,artNr:Int,varNr:Int,gebiNr:Int,sid:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var puar=0
    try {
      pStmt = con.prepareStatement(qryForgetgetDcNr)
      log.info("qryForgetgetDcNr :" + qryForgetgetDcNr)
      pStmt.setInt(1,artNr)
      pStmt.setInt(2,varNr)
      pStmt.setInt(3,gebiNr)
      pStmt.setInt(4,sid)
      rs = pStmt.executeQuery()
      while (rs.next()) {
             
                 puar = rs.getInt("DCNR")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getDcNr:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getDcNr:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    puar
 }
   
   def getAssortType(con: Connection,artNr:Int,varNr:Int,gebiNr:Int,sid:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var puar=0
    try {
      pStmt = con.prepareStatement(qryForgetgetAssortType)
      log.info("qryForgetgetAssortType :" + qryForgetgetAssortType)
      pStmt.setInt(1,artNr)
      pStmt.setInt(2,varNr)
      pStmt.setInt(3,gebiNr)
      pStmt.setInt(4,sid)
      rs = pStmt.executeQuery()
      while (rs.next()) {
             
                 puar = rs.getInt("bestell_typ")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getAssortType:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getAssortType:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    puar
 }
   
 
   
   val qryForGettingArtPuarDetails =""" SELECT DISTINCT 
e.eksg
FROM            zb_bestellung s,
zb_bkz_verteilung sa,
zb_eksg_xd e
WHERE           s.tid = sa.tid
AND             s.bestell_dat = Trunc(sysdate)
AND             s.eksg_xd_id=e.eksg_xd_id
AND             sa.art_nr=?
AND             sa.var=?
AND             sa.gebi_nr=?
AND             s.hier_lfd=? """
   
   val qryForGettingArtPuarDetailsforStoc =""" SELECT DISTINCT 
e.eksg
FROM            zb_bestellung s,
zb_bkz_verteilung sa,
zb_eksg_xd e
WHERE           s.tid = sa.tid
AND             s.bestell_dat = Trunc(sysdate)
AND             s.eksg_xd_id=e.eksg_xd_id
AND             sa.art_nr=?
AND             sa.var=?
AND             sa.gebi_nr=?
 """
   
   val qryForGettingArtProjectDetails = """ SELECT DISTINCT 
s.PROJEKT_XD_ID
FROM            zb_bestellung s,
zb_bkz_verteilung sa,
zb_eksg_xd e
WHERE           s.tid = sa.tid
AND             s.bestell_dat = Trunc(sysdate)
AND             s.eksg_xd_id=e.eksg_xd_id
AND             sa.art_nr=?
AND             sa.var=?
AND             sa.gebi_nr=?
AND             s.hier_lfd=? """
   
    val qryForGettingArtProjectDetailsforStoc = """ SELECT DISTINCT 
s.PROJEKT_XD_ID
FROM            zb_bestellung s,
zb_bkz_verteilung sa,
zb_eksg_xd e
WHERE           s.tid = sa.tid
AND             s.bestell_dat = Trunc(sysdate)
AND             s.eksg_xd_id=e.eksg_xd_id
AND             sa.art_nr=?
AND             sa.var=?
AND             sa.gebi_nr=?
"""
  
val qryforHierlfd = """ select hier_lfd from zb_rt_bkz2_view  where  bkz= ? and trunc(sysdate) between gueltig_ab and gueltig_bis """
 
val qryForgetprojektartikelId = """ SELECT 
DISTINCT 
sa.projektartikel_xd_id as projectartikelxdid
FROM  
zb_bestellung s,
zb_bkz_verteilung sa,
zb_eksg_xd e
WHERE 
s.tid = sa.tid 
AND s.bestell_dat =Trunc(sysdate)
AND s.eksg_xd_id = e.eksg_xd_id
AND sa.art_nr = ?
AND sa.var= ?
AND sa.gebi_nr= ?
AND s.hier_lfd=? """


val qryForgetgetDcNr =""" SELECT 
DISTINCT
s.lager_lief_nr as DCNR
FROM  
zb_bestellung s,
zb_bkz_verteilung sa,
zb_eksg_xd e
WHERE 
s.tid = sa.tid 
AND s.bestell_dat =Trunc(sysdate)
AND s.eksg_xd_id = e.eksg_xd_id
AND sa.art_nr = ?
AND sa.var= ?
AND sa.gebi_nr= ?
AND s.hier_lfd=? """

val qryForgetgetAssortType =""" SELECT 
DISTINCT 
bestell_typ
FROM  
zb_bestellung s,
zb_bkz_verteilung sa,
zb_eksg_xd e
WHERE 
s.tid = sa.tid 
AND s.bestell_dat =Trunc(sysdate)
AND s.eksg_xd_id = e.eksg_xd_id
AND sa.art_nr = ?
AND sa.var= ?
AND sa.gebi_nr= ?
AND s.hier_lfd=? """

}

