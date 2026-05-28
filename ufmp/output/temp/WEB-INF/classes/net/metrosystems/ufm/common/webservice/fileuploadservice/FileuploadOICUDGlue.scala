package net.metrosystems.ufm.common.webservice.fileuploadservice

import java.lang.{ Boolean => JBoolean }
import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.sql.Types
import java.text.SimpleDateFormat
import java.util.Date
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.DateUtil._
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.calc.CalcRoutine
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.orderimport.OIErrors
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDRoundParamEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignArticleEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignDCEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignSelectedEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignStoreEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignmentArticleGlue
import net.metrosystems.ufm.stockassignment.entity.StockOrderEntity
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.supplierassignment.entity.SAArticleEntity
import net.metrosystems.ufm.supplierassignment.entity.SACUDGlue
import net.metrosystems.ufm.supplierassignment.entity.SADCEntity
import net.metrosystems.ufm.supplierassignment.entity.SADCEntity
import net.metrosystems.ufm.supplierassignment.entity.SASelFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.SAStoreEntity
import net.metrosystems.ufm.dsd.entity.DSDOrdEntity
import net.metrosystems.ufm.dsd.entity.DSDOrdGlue
import net.metrosystems.ufm.dsd.entity.DSDOrdSelFilterEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.supplierassignment.entity.SAUtilGlue
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import net.metrosystems.ufm.common.util.BUBPUtilGlue
import net.metrosystems.ufm.common.util.BUBPUtilGlue
import net.metrosystems.ufm.orderimport.entity.OIQtyDistGlue

@serializable
class FileuploadOICUDGlue(filterEnty: Option[FileuploadOIFilterEntity]) {

 // def defaultMapping = (rs: ResultSet) => new OIInfoEntity(rs.getInt("puar"), rs.getString("fileName"), rs.getString("startDate"), if (rs.getString("endDate") != null) rs.getString("endDate") else "", rs.getString("status"), rs.getLong("execId"), rs.getString("createdBy"))

  //def loadAll() = _load("", Nil)
  //def load(id: Int) = _load("", List(id)).head
  def save() = {}
  val df = RootApp.dateFormat
  val BATCH_SIZE = 1000
  var result = 0
  var result1=0
  var result2=0
  var calcRoutine = new CalcRoutine()
  val FileuploadServiceGlue = new FileuploadServiceGlue()
  val artGlue = new StockAssignmentArticleGlue()
  lazy val puarId = getEksgId(filterEnty.get.puar)
  lazy val puar = filterEnty.get.puar
  lazy val qtyDist = FileuploadOIQtyDistGlue()

  val oiArtFunc = (oiEnty: FileuploadOIEntity) => { FileuploadOIGroupEntity(oiEnty.puar, oiEnty.art, oiEnty.variant, oiEnty.gebi, oiEnty.projektartikelId, oiEnty.dcNr, oiEnty.delDay, oiEnty.projID, oiEnty.assortType) }

  def processQtyDist(execId: Long, lbOIEnt: ListBuffer[FileuploadOIEntity],moqMap: HashMap[Long, Float]): Int = {
    var result = 0
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false)
      var mdResultMap = scala.collection.mutable.HashMap[Date, List[ArtDCStoreTreeEntity]]()

      /*  preparing the store list from artilce ,DC and store relation and assigning to article*/
      def buildArtDcStRelation(maxDelday: Date): List[ArtDCStoreTreeEntity] = {
        /* Get the art, dc, st info from in memory data */
        mdResultMap.get(maxDelday) match {
          case Some(artDcStLst) => artDcStLst
          case None => {
            val mdResult = RootApp.proxyMD.getArtDCStoreInfoMap(maxDelday).filter(ele => (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2 &&
              (maxDelday.compareTo(ele.fromDt) >= 0 && maxDelday.compareTo(ele.toDt) <= 0))); mdResultMap.+=(maxDelday -> mdResult); mdResult
          }
        }
      }
      // val validate = new OIValidation(ms); validate.setFilterEntity(Some(filterEnty))
      //Article info map to fetch valid articles for the current day to process the distributions
      val artInfoMap4CurrDay = RootApp.proxyMD.getArticleInfoMap().filter(ele => (filterEnty.get.loadedDate.compareTo(ele._2.fromDate) >= 0 && filterEnty.get.loadedDate.compareTo(ele._2.toDate) <= 0))

      def addDetails(lbOIEnt: ListBuffer[FileuploadOIEntity]) {

        lbOIEnt.foreach(enty => {

          var artInfoMap = scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]()
          enty.processType match {
            //here we are not allowing process type=2.In case if we want to add than add 2 in case.
            case 0 | 3 | 5 | 6 | 2 | 70 | 71 =>
              enty.isStockType = false; artInfoMap = artInfoMap4CurrDay
            case 4 =>
              enty.isStockType = false; artInfoMap = RootApp.proxyMD.getArticleInfoMap(enty.delDay, enty.avg)
            case 81 => {
            enty.isStockTypewithRemarks = true
            artInfoMap = RootApp.proxyMD.getArticleInfoMap(enty.delDay, enty.avg)
            }
            case 1 => {
              enty.isStockType = true
              artInfoMap = RootApp.proxyMD.getArticleInfoMap(enty.delDay, enty.avg)
            }
            case _ => enty.liErrorCode.append(OIErrors.INV_PROCESS_TYPE_014); artInfoMap = artInfoMap4CurrDay
          }

          /*set the additional  article information */
          if (artInfoMap.get(enty.avg) != None) setArticleInfo(artInfoMap, enty)

          if ((enty.isDistType) || (enty.isOMStockDist) || (enty.isOMBBXDRushDist) || (enty.isDsd)) isValidSID(enty, artInfoMap, mdResult = buildArtDcStRelation(enty.delDay))

        })
        setMOQandFactorFun(lbOIEnt.filter(_.liErrorCode.isEmpty).filter(ele => (ele.isStockType || ele.isStockTypewithRemarks || ele.isDsd)))
      }

      UFMUtils.log2db(RootAppConstants.TYPE_FILE_UPLOAD, "  start insDataInfo() with exec_id [" + execId + "]", "I", con)
     
      /* def getCheck={
     if (!filterEnty.get.osDelDayCheck)false else {
       
      if( lbOIEnt.filter { ele => ele.processType==4 }.length== lbOIEnt.filter { ele => DateUtil.isSameDay(ele.notChangedDeldate, ele.osCalDate)  }.length){  
          false
      }
      else true   
     }
      }*/
      
       var flag = !((lbOIEnt.exists { ele => ele.ProposedDate != null} )  || (lbOIEnt.exists { ele => (ele.dcHolidayDate != null && ele.processType==1)}))
       if(lbOIEnt.exists { ele =>ele.processType==71}){flag = false}
       if(flag) 
      result = insDataInfo(execId, lbOIEnt, con)
      else {
        if (!lbOIEnt.isEmpty)
          addDetails(lbOIEnt)
      }

      UFMUtils.log2db(RootAppConstants.TYPE_FILE_UPLOAD, " end insDataInfo () and start resetBBXDQty()  with exec_id [" + execId + "]", "I", con)
      val updateSollmenge = lbOIEnt.filter(_.processType == 6)

      if (updateSollmenge.size > 0) updateSoll(updateSollmenge, con)
      val bbxdArtSize = lbOIEnt.filter(ele => (ele.isBBXD || ele.isBBXDAuto) && (ele.processType == 0 || ele.processType == 6)).size
      
      

      if (bbxdArtSize > 0) result = resetBBXDQty(execId, con)
      if(FileuploadServiceGlue.flag == false){
       if (lbOIEnt.filter(ele => ele.isOMStockDist).size > 0) resetOMStockDistQty(execId, con)
       FileuploadServiceGlue.flag = true
       }

      UFMUtils.log2db(RootAppConstants.TYPE_FILE_UPLOAD, " end resetBBXDQty () and start bbxdAutoStasQtyDist() with exec_id [" + execId + "]", "I", con)

     // if (lbOIEnt.filter(ele => ele.isOrdDist).size > 0) result = bbxdAutoStasQtyDist(execId, lbOIEnt.filter(_.isOrdDist), con, moqMap)

      UFMUtils.log2db(RootAppConstants.TYPE_FILE_UPLOAD, " end bbxdAutoStasQtyDist () and start bbxdQtyDist() with exec_id [" + execId + "]", "I", con)

      if (bbxdArtSize > 0) result = bbxdQtyDist(execId, lbOIEnt.filter(ele => (ele.isBBXD || ele.isBBXDAuto) && (ele.processType == 0 || ele.processType == 6)), con)
      UFMUtils.log2db(RootAppConstants.TYPE_FILE_UPLOAD, " end bbxdQtyDist () and start createStockOrder() with exec_id [" + execId + "]", "I", con)

      if (lbOIEnt.filter(_.isStockType).size > 0) result = createStockOrder(lbOIEnt.filter(_.isStockType), execId, con)
      if (lbOIEnt.filter(_.isStockTypewithRemarks).size > 0) result = createStockOrder(lbOIEnt.filter(_.isStockTypewithRemarks), execId, con)
      UFMUtils.log2db(RootAppConstants.TYPE_FILE_UPLOAD, " end createStockOrder() and start OMStockDistFuture() with exec_id [" + execId + "]", "I", con)

      //if (lbOIEnt.filter(ele => ele.isOMStockDistFuture).size > 0) result = omStockQtyDist(execId, lbOIEnt.filter(_.isOMStockDistFuture), true, con, moqMap)
      //if (lbOIEnt.filter(ele => ele.isOMBBXDRushDist).size > 0) result = omRushQtyDist(execId, lbOIEnt.filter(_.isOMBBXDRushDist), true, con)
      if (lbOIEnt.filter(ele => ele.isOMStockDistCurrent).size > 0) result = omStockQtyDist(execId, lbOIEnt.filter(_.isOMStockDistCurrent), false, con, moqMap)
      if (lbOIEnt.filter(ele => ele.isDsd).size > 0) result = doDSDQtyDist(execId, lbOIEnt.filter(_.isDsd), con)
      if (lbOIEnt.filter(ele => ele.isStockOrderCorr).size > 0) result = doStocOrderCorr(execId, lbOIEnt.filter(_.isStockOrderCorr), con ,filterEnty.get.loggedInUserID)
      if (lbOIEnt.filter(ele => ele.isSupplierMoq).size > 0) result = doSupplierMoqInsertOrUpdate(execId, lbOIEnt.filter(_.isSupplierMoq), con ,filterEnty.get.loggedInUserID)
      //UFMUtils.log2db(RootAppConstants.TYPE_FILE_UPLOAD, " end OMStockDistFuture() and start OMStockDist() with exec_id [" + execId + "]", "I", con)

      UFMUtils.log2db(RootAppConstants.TYPE_FILE_UPLOAD, " end OMStockDist() with exec_id [" + execId + "]", "I", con)

      con.commit()
    } catch {
      case sqlE: SQLException => {
        UFMUtils.log2db(RootAppConstants.TYPE_FILE_UPLOAD, " processQtyDist () error with exec_id [" + execId + "]" + sqlE.getMessage(), "E", con)
        con.rollback()
        log.error("OICUDGlue() =>   processQtyDist() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        UFMUtils.log2db(RootAppConstants.TYPE_FILE_UPLOAD, " processQtyDist () error with exec_id [" + execId + "]" + e.getMessage(), "E", con)
        con.rollback()
        log.error("OICUDGlue() =>  processQtyDist() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try
    result
  } // end of  processQtyDist

  /*  insert file loading information  into  zb_import_info */
  def insFileLoandInfo(execId: Long, fileName: String, loggedInUserID: String): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {
      log.debug(" qry4InsFileLoadInfo :=>" + qry4InsFileLoadInfo)
      pstmt = con.prepareStatement(qry4InsFileLoadInfo)

      pstmt.setLong(1, execId)
      pstmt.setString(2, fileName)
      pstmt.setInt(3, filterEnty.get.puar)
      pstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date())) //START_DAT
      pstmt.setNull(5, Types.DATE) //END_DAT
      pstmt.setString(6, RootAppConstants.STATUS_IWO)
      /* To set the auditing fields */

      /* To set the maintenance fields */
      pstmt.setString(7, loggedInUserID) //ERST_PERS_NR
      pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
      pstmt.setString(9, loggedInUserID) //AEND_PERS_NR
      pstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT    
      //pstmt.setInt(11, if (filterEnty.get.osDelDayCheck) 1 else 0)
      pstmt.setInt(11, 0)
      pstmt.execute()

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   insFileLoandInfo() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  insFileLoandInfo() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    result

  } // end of insFileLoandInfo
  
  def updateFileLoandInfo(execId: Long,status:String): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {
      log.debug(" qryUpdFileLoadInfo :=>" + qryUpdFileLoadInfo)
      pstmt = con.prepareStatement(qryUpdFileLoadInfo)
      
      pstmt.setString(1, status)
      pstmt.setLong(2, execId)
      
      pstmt.execute()

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   updateFileLoandInfo() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  updateFileLoandInfo() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    result

  } // end of insFileLoandInfo

  /*  insert file loading  error information  into  zb_import_error_log */
  def insErrInfo(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity]): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    val DATA_SIZE = lbOIEnty.size

    try {

      log.debug(" qry4InsErrInfo :=>" + qry4InsErrInfo)
      pstmt = con.prepareStatement(qry4InsErrInfo)
      var i = 0
      lbOIEnty.foreach(ele => {
        i += 1
        pstmt.setLong(1, execId)
        pstmt.setInt(2, ele.art)
        pstmt.setInt(3, ele.variant)
        pstmt.setInt(4, ele.gebi)
        if(ele.isStockOrderCorr || (ele.sid==0 && ele.delDay==null)){
          pstmt.setInt(5, 0)
          pstmt.setDate(6, null)
        }
        else{
        (!ele.isPriceUpload) match {
          case true  => pstmt.setInt(5, ele.sid)
                        pstmt.setDate(6, DateUtil.toSqlDate(ele.delDay))
          case false => pstmt.setInt(5, 0)
                        pstmt.setDate(6, null)
        }
        }
        if(ele.isStockOrderCorr || ele.suppNo==None){
          pstmt.setNull(7, Types.INTEGER)
        }
        else{
        (ele.suppNo.isDefined) match {
          case true  => pstmt.setInt(7, (ele.suppNo.get))
          case false => pstmt.setNull(7, Types.INTEGER)
        }
        }

        pstmt.setInt(8, ele.projektartikelId)
        pstmt.setString(9, ele.liErrorCode.mkString(", "))
        pstmt.setInt(10, ele.processType)
         if(ele.isStockOrderCorr || (!ele.isStockType && ele.dcNr > 0)){
          pstmt.setInt(11, (ele.dcNr))
        }
        else{
        (ele.isStockType && ele.dcNr > 0) match {
          case true  => pstmt.setInt(11, (ele.dcNr))
          case false => pstmt.setNull(11, Types.INTEGER)
        }
        }

        pstmt.addBatch()

        if (i % BATCH_SIZE == 0)
          pstmt.executeBatch()

      }) // end of store  loop

      pstmt.executeBatch()

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   insErrInfo() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  insErrInfo() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()

    } //end of try
    result

  } // end of insErrInfo

  /*  insert file loading valid data information  into  zb_import_ord_qty */
  def insDataInfo(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val DATA_SIZE = lbOIEnty.size
    try {

      log.debug(" qry4InsDataInfo :=>" + qry4InsDataInfo)
      pstmt = con.prepareStatement(qry4InsDataInfo)
      var i = 0
      lbOIEnty.foreach(ele => {

        i += 1
        pstmt.setLong(1, execId)
        pstmt.setInt(2, ele.art)
        pstmt.setInt(3, ele.variant)
        pstmt.setInt(4, ele.gebi)
        if(ele.isStockOrderCorr){
          pstmt.setNull(5, Types.INTEGER)
          pstmt.setNull(6, Types.INTEGER)
        }
        else{
        pstmt.setInt(5, ele.subSysNr)
        pstmt.setInt(6, ele.hier_lfd)
        }
        pstmt.setFloat(7, ele.ordQty)
        pstmt.setLong(8, ele.projID)
        (ele.isPriceUpload || ele.isStockOrderCorr) match {
          case true  => pstmt.setTimestamp(9, null)
          case false => pstmt.setTimestamp(9, DateUtil.utilDateToSqlTimestamp(ele.delDay))
        }

        (ele.suppNo.isDefined) match {
          case true  => pstmt.setInt(10, (ele.suppNo.get))
          case false => pstmt.setNull(10, Types.INTEGER)
        }

        pstmt.setInt(11, ele.dcNr)
        pstmt.setInt(12, ele.projektartikelId)
        if(ele.isStockOrderCorr){
        pstmt.setLong(13, 0)
        }
        else{
          pstmt.setLong(13, ele.distTid)
        }
        if (ele.ordPrice > 0f) pstmt.setFloat(14, ele.ordPrice) else pstmt.setNull(14, java.sql.Types.INTEGER)
        pstmt.setLong(15, ele.processType)
        if (filterEnty != null) {
          /*(filterEnty.get.osDelDayCheck == true) match {
            case true  => pstmt.setInt(16, 1)
            case false => pstmt.setInt(16, 0)
          }*/
          pstmt.setInt(16, 0)
        }
        pstmt.addBatch()

        if (i % BATCH_SIZE == 0)
          pstmt.executeBatch()

      }) // end of store  loop

      pstmt.executeBatch()

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   insDataInfo() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  insDataInfo() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    if(result != -1)
    {
      
     // priceUpload(lbOIEnty.filter(_.isPriceUpload),con)
      
    }
    result

  } // end of insDataInfo
  
 /* // Uploading all price details in zb_avg_supplier_price table and master data table ma_var_lief_dat (Price Upload)
  def priceUpload(PriceUploadArt: ListBuffer[FileuploadOIEntity], con: Connection)
  {
    var result = 0
    var mdUpdate = true
    val bubpUtilGlue = new BUBPUtilGlue()
       try{
         if(!PriceUploadArt.isEmpty){
           val ArtPriceList = getSupplierArtPriceDetails(con)
           PriceUploadArt.foreach{ele=>
           val priceUploadArtEntity = OIPriceUploadArtEntity(ele.art,ele.variant,ele.gebi,ele.suppNo,ele.ordPrice)
           val compareArtSupplierString = ele.art.toString() + ele.variant.toString() + ele.gebi.toString() + ele.suppNo.get.toString()
           if(ArtPriceList.contains(compareArtSupplierString))
           {
             mdUpdate = updPriceUpload(priceUploadArtEntity,con)
           }
           else
           {
             mdUpdate = insPriceUpload(priceUploadArtEntity,con)
           }
           
           //to be upload into mster data table
           if(mdUpdate){
                 var MasterUpdateRecords = checkforMdUpd(priceUploadArtEntity,con)
                 if((MasterUpdateRecords._3.compareTo(DateUtil.getDate(DateUtil.MAX_DATE))==0) && (MasterUpdateRecords._2.compareTo(DateUtil.getDate(DateUtil.MAX_DATE)) < 0))
                 {
                   if(MasterUpdateRecords._2.compareTo(DateUtil.getNextDayDate())==0)
                   {
                      result = bubpUtilGlue.updateModifiedBubpInfo(priceUploadArtEntity.art,priceUploadArtEntity.variant,MasterUpdateRecords._2,DateUtil.getDate(DateUtil.MAX_DATE),priceUploadArtEntity.suppNo.get,filterEnty.get.loggedInUserID,priceUploadArtEntity.ordPrice)
                   }
                   else
                   {
                     result = bubpUtilGlue.terminateProcess(priceUploadArtEntity.art,priceUploadArtEntity.variant,DateUtil.getNextDayDate(),DateUtil.getPriviousDayDate(MasterUpdateRecords._2),priceUploadArtEntity.suppNo.get,filterEnty.get.loggedInUserID,priceUploadArtEntity.ordPrice)
                   }
                 }
                 else if((MasterUpdateRecords._3.compareTo(DateUtil.getDate(DateUtil.MAX_DATE))<0) && (MasterUpdateRecords._2.compareTo(DateUtil.getDate(DateUtil.MAX_DATE)) < 0))
                 {
                   result = bubpUtilGlue.updateModifiedBubpInfo(priceUploadArtEntity.art,priceUploadArtEntity.variant,MasterUpdateRecords._2,MasterUpdateRecords._3,priceUploadArtEntity.suppNo.get,filterEnty.get.loggedInUserID,priceUploadArtEntity.ordPrice)
                 }else if((MasterUpdateRecords._3.compareTo(DateUtil.getDate(DateUtil.MAX_DATE)) == 0) && (MasterUpdateRecords._2.compareTo(DateUtil.getDate(DateUtil.MAX_DATE)) == 0))
                 {
                   result = bubpUtilGlue.terminateProcess(priceUploadArtEntity.art,priceUploadArtEntity.variant,DateUtil.getNextDayDate(),DateUtil.getDate(DateUtil.MAX_DATE),priceUploadArtEntity.suppNo.get,filterEnty.get.loggedInUserID,priceUploadArtEntity.ordPrice)
                 }
             }
           
         }          
        }
       }catch{
      case sqlE: SQLException =>{      
        log.error("  SQL EXCEPTION IN priceUpload():", sqlE)     
      }  
      case e: Exception => {
              log.error("EXCEPTION IN priceUpload():", e)
           }
          }
    
  }*/
  
  // check in master data table ma_var_lief_dat to do terminate or update bubp in table
  
 /*def checkforMdUpd(priceUpdEnty:OIPriceUploadArtEntity,con: Connection): (Boolean,Date,Date) = 
 {
   var result = true
   var fromDate = DateUtil.getDate(DateUtil.MAX_DATE)
   var toDate = DateUtil.getDate(DateUtil.MAX_DATE)
   var pStmt: PreparedStatement = null
   var rs: ResultSet = null
   try{
     pStmt = con.prepareStatement(qryForGettingUpdateArtCount)
     log.info("qryForGettingUpdateArtCount:" + qryForGettingUpdateArtCount)
     pStmt.setInt(1, priceUpdEnty.art)
     pStmt.setInt(2, priceUpdEnty.variant)
     pStmt.setInt(3, priceUpdEnty.suppNo.get)
     pStmt.setDate(4, DateUtil.toSqlDate(DateUtil.getNextDayDate()))
     var rs = pStmt.executeQuery()
     while (rs.next()) {
          fromDate = rs.getDate("fromDate")
          toDate = rs.getDate("toDate")
     }
    }catch {
      case sqlE: SQLException =>{      
        log.error("  SQL EXCEPTION IN checkforUpd() master data price Upload: For Article: "+priceUpdEnty.art+" Varient: "+priceUpdEnty.variant+" Supplier Number: "+priceUpdEnty.suppNo.get+"", sqlE)     
      }  
      case e: Exception => {
        log.error("  SQL EXCEPTION IN checkforUpd() master data price Upload: For Article: "+priceUpdEnty.art+" Varient: "+priceUpdEnty.variant+" Supplier Number: "+priceUpdEnty.suppNo.get+"", e)     

           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    
   (result,fromDate,toDate)
 }*/
  
 //Fetching all the price details of articles from zb_avg_supplier_price to do insert or update (Price Upload)
 
 def getSupplierArtPriceDetails(con: Connection):ListBuffer[String]=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val ArtPriceList = new ListBuffer[String]
    try {
      pStmt = con.prepareStatement(qryForGettingArtPriceDetails)
      log.info("qryForGettingArtPriceDetails :" + qryForGettingArtPriceDetails)
      rs = pStmt.executeQuery()
      while (rs.next()) {
              
                  ArtPriceList += rs.getInt("ART_NR").toString() + rs.getInt("VAR").toString() + rs.getInt("GEBI_NR").toString() + rs.getInt("LIEF_NR")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getSupplierArtPriceDetails:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getSupplierArtPriceDetails:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    ArtPriceList
 }
 
 //Inserting Data into zb_avg_supplier_price(Price Upload)
 
 /* def insPriceUpload(lbOIEnty: OIPriceUploadArtEntity,con: Connection):Boolean =
  {
    var result = true
    var pstmt: PreparedStatement = null
    try {     
         log.debug(" qry4InsertPriceUploadFinal :=>" + qry4InsertPriceUploadFinal)
         pstmt = con.prepareStatement(qry4InsertPriceUploadFinal)
         pstmt.setInt(1, lbOIEnty.art)
         pstmt.setInt(2, lbOIEnty.variant)
         pstmt.setInt(3, lbOIEnty.gebi)
         pstmt.setInt(4, lbOIEnty.suppNo.get)
         pstmt.setFloat(5, lbOIEnty.ordPrice)
         pstmt.setString(6, filterEnty.get.loggedInUserID) //ERST_PERS_NR
         pstmt.setTimestamp(7, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
         pstmt.setString(8, filterEnty.get.loggedInUserID) //AEND_PERS_NR
         pstmt.setTimestamp(9, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT 
         pstmt.execute()
      
    
    }catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   insertPriceUploadFinal() SQL operation is failed For Article:"+lbOIEnty.art+" Varient: "+lbOIEnty.variant+" Gebi Number: "+lbOIEnty.gebi+" Supplier Number: "+lbOIEnty.suppNo.get+"", sqlE)
        result = false     
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  insertPriceUploadFinal() operation is failed For Article:"+lbOIEnty.art+" Varient: "+lbOIEnty.variant+" Gebi Number: "+lbOIEnty.gebi+" Supplier Number: "+lbOIEnty.suppNo.get+"", e)
        result = false
        
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
    }
    result
  }*/
   
  //Update Price in zb_avg_supplier_price(Price Upload)
  
 /* def updPriceUpload(lbOIEnty: OIPriceUploadArtEntity,con: Connection): Boolean =
  {
    var result = true
    var cnt =0
    var pstmt: PreparedStatement = null
    try {   
         log.debug(" qryForUpdateArtPriceDetails :=>" + qryForUpdateArtPriceDetails)
         pstmt = con.prepareStatement(qryForUpdateArtPriceDetails)
         pstmt.setFloat(1, lbOIEnty.ordPrice)
         pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))//LETZ_AEND_DAT
         pstmt.setString(3, filterEnty.get.loggedInUserID)//AEND_PERS_NR
         pstmt.setInt(4, lbOIEnty.art)
         pstmt.setInt(5, lbOIEnty.variant)
         pstmt.setInt(6, lbOIEnty.gebi) 
         pstmt.setInt(7, lbOIEnty.suppNo.get) 
         cnt = pstmt.executeUpdate()
         if (cnt <= 0){
           log.error("OICUDGlue() =>   UpdatePriceUploadFinal() Update failed For Article:"+lbOIEnty.art+" Varient: "+lbOIEnty.variant+" Gebi Number: "+lbOIEnty.gebi+" Supplier Number: "+lbOIEnty.suppNo.get+"")
           result = false
         }
         
      
    
    }catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   UpdatePriceUploadFinal() SQL operation is failed For Article:"+lbOIEnty.art+" Varient: "+lbOIEnty.variant+" Gebi Number: "+lbOIEnty.gebi+" Supplier Number: "+lbOIEnty.suppNo.get+"", sqlE)
        result = false
 
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  UpdatePriceUploadFinal() operation is failed For Article:"+lbOIEnty.art+" Varient: "+lbOIEnty.variant+" Gebi Number: "+lbOIEnty.gebi+" Supplier Number: "+lbOIEnty.suppNo.get+"", e)
        result = false
        
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
    }
    result
  }*/
  
  /*  insert file loading valid data information  into  zb_import_ord_qty */
  def insDateChangeDataInfo(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], filterEnty: FileuploadOIFilterEntity = null): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val DATA_SIZE = lbOIEnty.size
    var con: Connection = null
    try {

      log.debug(" qry4InsDataInfo :=>" + qry4InsDateChangeDataInfo)
      con = RootApp.datasource.getConnection
      pstmt = con.prepareStatement(qry4InsDateChangeDataInfo)
      var i = 0
      lbOIEnty.foreach(ele => {

        i += 1
        pstmt.setLong(1, execId)
        pstmt.setInt(2, ele.art)
        pstmt.setInt(3, ele.variant)
        pstmt.setInt(4, ele.gebi)
        pstmt.setInt(5, ele.subSysNr)
        (ele.hier_lfd != -1) match {
          case true  => pstmt.setInt(6, ele.hier_lfd)
          case false => pstmt.setNull(6, Types.INTEGER)
        }

        pstmt.setFloat(7, ele.ordQty)
        pstmt.setLong(8, ele.projID)
        pstmt.setTimestamp(9, DateUtil.utilDateToSqlTimestamp(ele.delDay))

        (ele.suppNo.isDefined) match {
          case true  => pstmt.setInt(10, (ele.suppNo.get))
          case false => pstmt.setNull(10, Types.INTEGER)
        }
        (ele.dcNr != -1) match {
          case true  => pstmt.setInt(11, ele.dcNr)
          case false => pstmt.setNull(11, Types.INTEGER)
        }
        pstmt.setInt(12, ele.projektartikelId)
        pstmt.setLong(13, ele.distTid)
        if (ele.ordPrice > 0f) pstmt.setFloat(14, ele.ordPrice) else pstmt.setNull(14, java.sql.Types.INTEGER)
        pstmt.setLong(15, ele.processType)
        (ele.ProposedDate != null) match {
          case true  => pstmt.setDate(16, DateUtil.toSqlDate(ele.ProposedDate))
          case false => pstmt.setNull(16, Types.DATE)
        }
        (ele.osCalDate != null) match {
          case true  => pstmt.setDate(17, DateUtil.toSqlDate(ele.osCalDate))
          case false => pstmt.setNull(17, Types.DATE)
        }
        if (filterEnty != null) {
          /*(filterEnty.osDelDayCheck == true) match {
            case true  => pstmt.setInt(18, 1)
            case false => pstmt.setInt(18, 0)
          }*/
          pstmt.setInt(18, 0)
        }
        if(ele.processType!=1){
        (ele.dcCalDate != null) match {
          case true  => pstmt.setDate(19, DateUtil.toSqlDate(ele.dcCalDate))
          case false => pstmt.setNull(19, Types.DATE)
        }
        }else{
        (ele.dcHolidayDate != null) match {
          case true  => pstmt.setDate(19, DateUtil.toSqlDate(ele.dcHolidayDate))
          case false => pstmt.setNull(19, Types.DATE)
        }
        }
        pstmt.addBatch()

        if (i % BATCH_SIZE == 0)
          pstmt.executeBatch()

      }) // end of store  loop

      pstmt.executeBatch()

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   insDateChangeDataInfo() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  insDateChangeDataInfo() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    result

  } // end of insDataInfo  

  /**
   * Update the status of the file loading in  zb_import_ord_qty.status
   */
  def updFileLoadStatus(execId: Long, status: String) {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    try {
      log.debug(" qry4UpdFileLoadStatus :=>" + qry4UpdFileLoadStatus)
      pstmt = con.prepareStatement(qry4UpdFileLoadStatus)
      pstmt.setString(1, status)
      pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmt.setLong(3, execId)
      pstmt.execute()

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   updFileLoadStatus() SQL operation is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  updFileLoadStatus() operation is failed:", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try 
  } // end of updFileLoadStatus

  /**
   * STAS/BBXDAuto order dist
   */
 /* def bbxdAutoStasQtyDist(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection, moqMap: HashMap[Long, Float]): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val dateFormat = new SimpleDateFormat("dd.MM.yyyy")
    var qtyDist = OIQtyDistGlue()
    val lbArts = ListBuffer[StockAssignArticleEntity]()
    try {
      val oiGrp = lbOIEnty.groupBy(oiArtFunc)
      oiGrp.foreach(grpEle => {
        val oigEnty = grpEle._1; val lbOIEnty = grpEle._2
        val oiEnty = lbOIEnty.head
        val stHierLfdStr = lbOIEnty.map(_.hier_lfd).mkString(", ")

        val filterEnty = StockAssignSelectedEntity(oigEnty.projID.toInt, "", oigEnty.puar, oiEnty.loadedDate, dateFormat.format(oiEnty.delDay), "1+2", false, false, "", "", "", "", "", "", "", "")
        filterEnty.stHierLfdStr_=(stHierLfdStr); filterEnty.loggedInUserID_=(this.filterEnty.get.loggedInUserID)
        oigEnty.isBBXDAuto match { case true => filterEnty.distType_=(RootAppConstants.BBST_TYP); case false => /* Do nothing */ }

        val artMap = qtyDist.getArticle(filterEnty, grpEle, con)

        /**If no data found for the given criteria */
        if (!artMap.isEmpty) {
          (artMap.get(oigEnty.avg).isDefined) match {
            case true => {
              val article = artMap.get(oigEnty.avg).get
              doInitialize(article)
              article.evaluateCalcFields
              article.setChangeType(StateChangeType.UPDATE)
              article.reqPerc__=(moqMap.get(filterEnty.projektID).get)
              article.dcEntities.foreach(dc => {
                lbOIEnty.filter(_.dcNr == dc.dcno).foreach(oiEnty => {
                  val stLi = dc.stEntities.filter(_.hier_lfd == oiEnty.hier_lfd)
                  (stLi.nonEmpty) match {
                    case true => {
                      val st = stLi.head
                      log.debug(" Ord Qty:" + oiEnty.ordQty)
                      st.assQty_=(getRoundedQty(dc.moq, dc.orderFactor, oiEnty.ordQty))
                      oiEnty.qtyRounded_=(st.assQty)
                      val calcEnty = article.doRunCalcRoutine(article.STORE, calcRoutine, reqPerc = article.reqPerc)
                      val negDCLi = calcEnty.get.distEntity.filter(calcDc => calcDc.dcNr == dc.dcno && calcDc.remQty < 0)
                      if (negDCLi.nonEmpty) {
                        oiEnty.qtyDeficit_=(Math.abs(negDCLi.head.remQty))
                        if (!oiEnty.isBBXDAuto && !oiEnty.isSollmengeDist) oiEnty.liErrorCode.append(OIErrors.INV_REM_STOC_101)
                        if (st.assQty > oiEnty.qtyDeficit) {
                          st.assQty_=(st.assQty - oiEnty.qtyDeficit)
                          article.doRunCalcRoutine(article.STORE, calcRoutine, reqPerc = article.reqPerc)
                        }
                      }
                    }
                    case false => log.error("The file upload requested store is not exists:" + oiEnty) /* Do nothing */
                  }
                  article.evaluateCalcFields
                })
              })

              artGlue.doArticleUpdation(article, filterEnty, con)

              lbArts.append(article)
            }
            case false => log.error("Unable to convert STAS record form FileuploadOIEntity" + oigEnty.avg)
          }
        } else {
          log.error("No data found fo the given criteria , avg : " + oigEnty.avg)
          oiEnty.liErrorCode.append(OIErrors.NO_DATA_FOUND)
        }
      })

      /* Insert stas error records */
      val liErrArts = lbOIEnty.filter(_.liErrorCode.nonEmpty)
      (liErrArts.size > 0) match {
        case true => {
          log.info("Number of stas error articles:" + liErrArts.size)
          val insErrStatus = insErrInfo(execId, liErrArts)
          insErrStatus match { case 0 => log.info("Insert stas error articles operation is success"); case x => log.error("Insert stas error articles operation is failed with error code:" + x) }
        }
        case _ => log.info("No error records found")
      }

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   bbxdQtyDist() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  bbxdQtyDist() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  bbxdAutoStasQtyDist*/

  /**
   * STAS/BBXDAuto order dist  for OM
   */
  def omStockQtyDist(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], ords4NewToOld: Boolean, con: Connection, moqMap: HashMap[Long, Float]): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val dateFormat = new SimpleDateFormat("dd.MM.yyyy")
    val lbArts = ListBuffer[StockAssignArticleEntity]()
    try {
      val oiGrp = lbOIEnty.groupBy(oiArtFunc)
      oiGrp.foreach(grpEle => {
        val oigEnty = grpEle._1; val lbOIEnty = grpEle._2
        val oiEnty = lbOIEnty.head
        val stHierLfdStr = lbOIEnty.map(_.hier_lfd).mkString(", ")

        val filterEnty = StockAssignSelectedEntity(oigEnty.projID.toInt, "", oigEnty.puar, oiEnty.loadedDate, dateFormat.format(oiEnty.delDay), "1+2", false, false, "", "", "", "", "", "", "", "")

        filterEnty.stHierLfdStr_=(stHierLfdStr); filterEnty.loggedInUserID_=(this.filterEnty.get.loggedInUserID)

        oigEnty.isBBXDAuto match { case true => filterEnty.distType_=(RootAppConstants.BBST_TYP); case false => /* Do nothing */ }

        val artMap = qtyDist.getArticles4OMQtyDist(filterEnty, oigEnty, lbOIEnty, ords4NewToOld, con)
        /**If no data found for the given criteria */
        if (!artMap.isEmpty) {
          (artMap.get(oigEnty.avg).isDefined) match {
            case true => {
              val article = artMap.get(oigEnty.avg).get
              doInitialize(article)
              article.evaluateCalcFields
              article.setChangeType(StateChangeType.UPDATE)
              article.reqPerc__=(moqMap.get(filterEnty.projektID).get)
              article.dcEntities.foreach(dc => {
                lbOIEnty.filter(_.dcNr == dc.dcno).foreach(oiEnty => {
                  val oiEntyQty = oiEnty.ordQty
                  val stLi = dc.stEntities.filter(_.hier_lfd == oiEnty.hier_lfd)
                  (stLi.nonEmpty) match {
                    case true => {
                      val st = stLi.head
                      log.debug(" Ord Qty:" + oiEnty.ordQty)
                      if(oiEnty.ordQty>dc._remQty && dc._moq>0f){
                        val temp =  Math.floor(dc._remQty / dc._moq) 
                       oiEnty.ordQty= (temp * dc._moq).toFloat
                      }
                      st.assQty_=(getRoundedQty(dc.moq, dc.orderFactor, oiEnty.ordQty))
                      oiEnty.qtyRounded_=(st.assQty)
                      if(oiEnty.qtyRounded==0f){
                        oiEnty.liErrorCode.append(OIErrors.INV_REM_STOC_101)
                      }
                      val calcEnty = article.doRunCalcRoutine(article.STORE, calcRoutine, oiEnty.dcNr, ords4NewToOld, article.reqPerc)
                      val negDCLi = calcEnty.get.distEntity.filter(calcDc => calcDc.dcNr == dc.dcno && calcDc.remQty < 0)
                      if (negDCLi.nonEmpty) {
                        oiEnty.qtyDeficit_=(Math.abs(negDCLi.head.remQty))
                        if (st.assQty == oiEnty.qtyDeficit) {
                        // oiEnty.liErrorCode.append(OIErrors.INV_REM_STOC_101)
                        }
                        if (st.assQty > oiEnty.qtyDeficit) {
                          val temp=dc.remQty
                          st.assQty_=(st.assQty - oiEnty.qtyDeficit)
                          article.doRunCalcRoutine(article.STORE, calcRoutine, oiEnty.dcNr, ords4NewToOld, article.reqPerc)
                        }
                      }
                    }
                    case false => log.error("The file upload requested store is not exists:" + oiEnty) /* Do nothing */
                  }
                  article.evaluateCalcFields
                  oiEnty.ordQty=oiEntyQty
                })
              })

              qtyDist.insertArticleOfPRED(article, filterEnty, execId, con)
              lbArts.append(article)
              lbOIEnty.foreach(ele=>{
              val bestelNr = getBestellNr(con,ele.art,ele.variant,ele.gebi,ele.hier_lfd)
              insertRecordswithRemarks(bestelNr ,lbOIEnty, con)
              })
            }
            case false => log.error("Unable to convert STAS record form FileuploadOIEntity" + oigEnty.avg)
          }
        } else {
          log.error("No data found fo the given criteria , avg : " + oigEnty.avg)
          oiEnty.liErrorCode.append(OIErrors.NO_DATA_FOUND)
        }
      })

      /* Insert stas error records */
      val liErrArts = lbOIEnty.filter(_.liErrorCode.nonEmpty)
      (liErrArts.size > 0) match {
        case true => {
          log.info("Number of OMSD error articles:" + liErrArts.size)
          //val insErrStatus = insErrInfo(execId, liErrArts)
          //insErrStatus match { case 0 => log.info("Insert stas error articles operation is success"); case x => log.error("Insert stas error articles operation is failed with error code:" + x) }
        }
        case _ => log.info("No error records found")
      }
      

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   omStockQtyDist() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  omStockQtyDist() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  bbxdAutoStasQtyDist for OM*/
 /* def omRushQtyDist(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], ords4NewToOld: Boolean, con: Connection): Int = {

    var result = 0
    var pstmt: PreparedStatement = null
    val dateFormat = new SimpleDateFormat("dd.MM.yyyy")
    val lbArts = ListBuffer[StockAssignArticleEntity]()
    try {
      //puar setting
      val eksg = filterEnty.isDefined match {
        case true => filterEnty.get.puar
        case _    => 0
      }
      //puar_id setting
      val eksgId = getEksgId(eksg)
      val rushArtMap = qtyDist.getArticles4Rush(eksg, lbOIEnty, con)
      rushArtMap.foreach(ele => {
        val supDCDelday = ele._1
        ele._2.foreach { ele =>
          qtyDist.doSave4Rush(ele, supDCDelday._1, supDCDelday._2, filterEnty.get.loggedInUserID, eksgId, true, execId, con)
        }
      })
      if (rushArtMap != null) {
        rushArtMap.foreach(sele => {
          if (sele._2.isEmpty) {
            val errorlist = lbOIEnty.filter { ele => ((ele.suppNo.getOrElse(0) == sele._1._1.getOrElse(0)) && (ele.dcNr == sele._1._2) && (ele.delDay == sele._1._3)) }
            errorlist.foreach { (ele => ele.liErrorCode.append(OIErrors.INV_ART_DEL_DATE_004)) }
          }
        })
      }

      /* To check price is maintained consistently*/
      if (lbOIEnty != null && !lbOIEnty.isEmpty)
        isPriceMaintainedCorrectly(lbOIEnty)
      /* Insert stas error records */
      val liErrArts = lbOIEnty.filter(_.liErrorCode.nonEmpty)
      (liErrArts.size > 0) match {
        case true => {
          log.info("Number of OMSD error articles:" + liErrArts.size)
          val insErrStatus = insErrInfo(execId, liErrArts)
          insErrStatus match { case 0 => log.info("Insert stas error articles operation is success"); case x => log.error("Insert stas error articles operation is failed with error code:" + x) }
        }
        case _ => log.info("No error records found")
      }

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   omStockQtyDist() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  omStockQtyDist() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result

  }*/

  def doDSDQtyDist(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): Int = {
    var result = 0
    try {
      lbOIEnty.groupBy(ele => (ele.delDay, ele.hier_lfd, ele.suppNo)).foreach(ele => pushToDSD(ele._1._1, ele._1._2, ele._1._3.get, ele._2, execId))
    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   doDSDQtyDist() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  doDSDQtyDist() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
    } //end of try
    result
  }

  /**Check if price maintained consistently*/
  def isPriceMaintainedCorrectly(lbIOEnty: ListBuffer[FileuploadOIEntity]) = {
    try {
      lbIOEnty.groupBy { ele => (ele.art, ele.dcNr, ele.delDay, ele.suppNo) }.foreach { ele =>
        {
          ele._2.map { _.ordPrice }.distinct.size > 1 match {
            case false => {}
            case true  => ele._2.map(_.liErrorCode.append(OIErrors.PRICE_MAINTAINED_INCONSISTENTLY_016))
          }
        }
      }
    } catch {
      case e: Exception => log.error("unable to check is priceMaintained consistently", e)
    }
  }

  def doInitialize(artEnty: StockAssignArticleEntity) = {
    artEnty.dcEntities.foreach(dcEnty => {
      /* To set the selected order status of an order (will be used in StockDetails dialog), 
     * if it is not exists it will be deleted from orderList param */
      var exisOrdNoLi = dcEnty.ordStMap.keySet.toList
      dcEnty.orderList.foreach(ordEnty => {
        /* As dc always fetching all orders, here we are filtering it.
       * if the order is not distributed it will not find the entry in the ordstmap, 
     * so remove that order from order list */
        if (!(exisOrdNoLi.contains(ordEnty.ordNo)) && ordEnty.getChangeType == StateChangeType.NONE) {
          dcEnty.orderList.-=(ordEnty)
        }
      })
    })
  }

  /**Rounding the  quantity based on dc moq*/
  def getRoundedQty(moq: Float, ordFactor: Boolean, assQty: Float): Float = {
    log.info("Order Quantity in FU Entered before Moq Roundup is " + assQty)
    log.info(" DC MOQ: " + moq + " and Order factor is :" + ordFactor)
    val roundedQty = if (ordFactor) UFMUtils.getRounded2MOQNew(assQty, moq, ordFactor)
    else if (!ordFactor && assQty <= moq) moq else assQty
    log.info("Order Quantity in FU after Moq Roundup is " + roundedQty)
    roundedQty
  }
  
  def doStocOrderCorr(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection ,loginUserId:String): Int = {
    var result = 0
    var flag = false
    var errorFlag=false
    try {
     lbOIEnty.foreach(enty => {
        enty.processType match {
          case 70 => 
             var StockOrders=getStockOrdData(enty.art,enty.variant,enty.gebi,enty.dcNr) 
             var groupAVGDCSupp=StockOrders.groupBy{ element =>( element._2,element._3,element._4,element._14)}
             var key=(enty.art,enty.variant,enty.gebi,enty.dcNr)
             if(groupAVGDCSupp.contains(key)){
               //For reducing the stock by stocOrder Corr
               if(enty.ordQty < 0f){
                 var getOrders = groupAVGDCSupp.get(key).get
                 for(i<-getOrders){
                    var grQty=0f
                    var distQty=0f
                     if(i._16 > 0f && i._16 != null){
                     if((enty.ordQty).abs >= i._16 ){
                       if(i._18==0){
                       enty.ordQty = (enty.ordQty).abs - i._16 
                       grQty=0f
                       }
                       if(i._18>0){
                         distQty=i._16-i._18
                         if((enty.ordQty).abs  >= distQty){
                         enty.ordQty = (enty.ordQty).abs - distQty 
                         grQty=i._18
                         }
                         else{
                           grQty=i._16 - (enty.ordQty).abs
                           enty.ordQty=0f
                         }
                       }
                     }
                     else{
                       if(i._18==0){
                       grQty = i._16 - (enty.ordQty).abs 
                       enty.ordQty=0f
                       }
                       if(i._18>0){
                         distQty=i._16-i._18
                         if((enty.ordQty).abs  >= distQty){
                         enty.ordQty = distQty - (enty.ordQty).abs 
                         grQty=i._18
                         }
                         else{
                           grQty=i._16 - (enty.ordQty).abs
                           enty.ordQty=0f
                         }
                         
                       }
                       
                     }
                     doUpdate(grQty,i._17,i._12,i._2,i._3,i._4,i._8,i._1,loginUserId,i._16)
                   }
                 }
                 
                 if(enty.ordQty > 0f){
                   enty.liErrorCode.append(OIErrors.QUNATITY_ADJUSTED_INCONSISTENTLY_019)
                   errorFlag=true
                   log.info("cant be distributed"+enty.ordQty +"as GrQty goes Negative"+enty.art)
                 }
                 flag = true
                 if(flag == true && enty.ordQty < 0f){
                 enty.ordQty = (enty.ordQty).abs
                 enty.liErrorCode.append(OIErrors.QUNATITY_ADJUSTED_INCONSISTENTLY_019)
                 errorFlag=true
                 log.info("cant be distributed"+enty.ordQty +"as GrQty goes Negative"+enty.art)
               }
                 
               }
               //For increasing the stock by stocOrder Corr
               if(enty.ordQty > 0f && flag==false){
                 var grQty = 0f
                 var getrecentOrders=groupAVGDCSupp.get(key).get.reverse.head
                 if(getrecentOrders._16 == null || getrecentOrders._16 == 0f){
                   grQty = enty.ordQty
                 }
                 if(getrecentOrders._16 > 0f){
                  grQty = enty.ordQty + getrecentOrders._16
                 }
                 doUpdate(grQty,getrecentOrders._17,getrecentOrders._12,getrecentOrders._2,getrecentOrders._3,getrecentOrders._4,getrecentOrders._8,getrecentOrders._1,loginUserId,getrecentOrders._16)
               }
                 
               
             }
             if(!groupAVGDCSupp.contains(key)){
               enty.liErrorCode.append(OIErrors.NO_DATA_FOUND)
               errorFlag=true
             }
            
       
        }
        flag=false
      })
      if(errorFlag){
        insErrInfo(execId, lbOIEnty.filter { ele => !ele.liErrorCode.isEmpty })
      }
      
    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   doStocOrderCorr() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  doStocOrderCorr() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
    } //end of try
    result
  }
  
  //To get Stock Orders Data for Stock Order Corr
  def getStockOrdData(artNr:Int,varNr:Int,gebiNr:Int,dcNr:Int) = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var result = ListBuffer[(Long, Int, Int ,Int ,Int,Int,Date, Int, Int ,Int ,String,String,Date, Int, Int ,Float ,Float,Float,Float)]()
    var supNr: Int=0
    try {   
      
      
      pstmt = con.prepareStatement(getStocOrdQuery)
      pstmt.setInt(1,artNr)
      pstmt.setInt(2,varNr)
      pstmt.setInt(3,gebiNr)
      pstmt.setInt(4,dcNr)
      
      
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result.+=((rs.getLong(1),rs.getInt(2),rs.getInt(3),rs.getInt(4),rs.getInt(5),rs.getInt(6),rs.getDate(7),rs.getInt(8),rs.getInt(9),rs.getInt(10),rs.getString(11),rs.getString(12),rs.getDate(13),rs.getInt(14),rs.getInt(15),rs.getFloat(16),rs.getFloat(17),rs.getFloat(18),rs.getFloat(19)))
      }
      if(rs !=null) rs.close()
    
    }catch {
      case sqlE: SQLException => {
        log.error("getStockOrdData() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getStockOrdData() operation is failed ")
        throw e
      }

    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  } // end of getStockOrdData
  
   /*
   * update the stock correction
   */
   def doUpdate (grQty:Float,box:Float,artStatus:String,artNr:Int,varNr:Int,gebiNr:Int,ordNr:Int,tid:Long,loginUserId:String,orginQty:Float) : Int = {
     var retResult = 0
     val con = RootApp.datasource.getConnection()
     val dateFormat = DateUtil.dateFormat
     var  updPstmt:PreparedStatement = null
       
     try {
         /* update query  */
      updPstmt   = con.prepareStatement(updateQueryforCorr)
      log.debug(" updQuery:"+updateQueryforCorr)
                     
              
               /* Updating the order qty and price
               */
              
               if( grQty.toString != null) {
                  updPstmt.setFloat(1,grQty)  //liefer_menge
                  updPstmt.setFloat(2,grQty)  //we_menge
                  
                  if(box > 0f &&  (grQty.toString != null && grQty.toFloat  > 0f ) )
                  {
                  var size = orginQty / box
                  
                    var boxInfo = grQty / size
                    
                     updPstmt.setFloat(3,boxInfo)                                       //we_box
                  }else{
                     if(box == -1) updPstmt.setString(3,null) else updPstmt.setInt(3,0)  
                  }
                
               }  
               else { 
                 updPstmt.setString(1,null)  //liefer_menge
                 updPstmt.setString(2,null)  //we_menge
                 updPstmt.setString(3,null)  //we_box
               }
               
               
               
               /* To set the maintenance fields */           
               updPstmt.setString(4,loginUserId)
               updPstmt.setTimestamp(5,DateUtil.utilDateToSqlTimestamp(new Date()))
               updPstmt.setString(6,artStatus)
              /*
               * where Clause 
               */
               updPstmt.setInt(7,artNr)
               updPstmt.setInt(8,varNr)
               updPstmt.setInt(9,gebiNr)
               updPstmt.setLong(10,ordNr.toLong)
               updPstmt.setLong(11,tid)
               
               
              /* To execute the query to update a record*/
                 val result= updPstmt.executeUpdate()
                 
          
             
         

     }catch {     
      case e:Exception => {
        retResult = -1
        log.error("doUpdate of orders  is failed:" ,e)
        throw e
      }
    } finally {     
      /* do finally operations */
      if (updPstmt != null) updPstmt.close()
      if (con != null) con.close()
    }//end of try
    retResult
  } // end of doUpdate
   
 //To Insert Or Update Supplier MOQ
   def doSupplierMoqInsertOrUpdate(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection ,loginUserId:String): Int = {
    var result = 0
    try {
     lbOIEnty.foreach(enty => {
        enty.processType match {
          case 71 => 
            var artSupList = getSupplierArtMoqDetails()
           val compareArtSupplierString = enty.art.toString() + enty.variant.toString() + enty.gebi.toString() + enty.suppNo.get.toString()
           
            if(!artSupList.contains(compareArtSupplierString)){
              if(enty.ordQty.toString!=null){
              insSupplierMoq(enty.art,enty.variant,enty.gebi,enty.suppNo.get,enty.ordQty,loginUserId)
              
              }
            }
            if(artSupList.contains(compareArtSupplierString)){
             if(enty.ordQty.toString !=null){
               updSuppArtMoq(enty.art,enty.variant,enty.gebi,enty.suppNo.get,enty.ordQty,loginUserId)
              
             }
            }
            
       
        }
      })
      
    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   doSupplierMoqInsertOrUpdate() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  doSupplierMoqInsertOrUpdate() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
    } //end of try
    result
  }
   
   //To get Supplier MOQ details in zb_avg_supplier_moq Table
     def getSupplierArtMoqDetails():ListBuffer[String]=
 {
     val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val artSuppList = new ListBuffer[String]
    try {
      pStmt = con.prepareStatement(artSuppMoqQuery)
      log.info("qryForGettingArtSupplierMoqDetails :" + artSuppMoqQuery)
      rs = pStmt.executeQuery()
      while (rs.next()) {
              
                  artSuppList += rs.getInt("ART_NR").toString() + rs.getInt("VAR").toString() + rs.getInt("GEBI_NR").toString() + rs.getInt("LIEF_NR")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getSupplierArtMoqDetails:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getSupplierArtMoqDetails:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
          
    artSuppList
 }
 
 //To Insert Supplier MOQ details in zb_avg_supplier_moq Table
def insSupplierMoq(artNr:Int,varNr:Int,gebiNr:Int,suppNr:Int,moq:Float,loggedInUserID:String): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {
      log.debug(" qry4InSupplierMoq :=>" + qry4InSupplierMoq)
      pstmt = con.prepareStatement(qry4InSupplierMoq)
      
      pstmt.setInt(1, artNr)
      pstmt.setInt(2, varNr)
      pstmt.setInt(3, gebiNr)
      pstmt.setInt(4, suppNr) //START_DAT
      pstmt.setFloat(5, moq) //END_DAT
      pstmt.setString(6, loggedInUserID) //ERST_PERS_NR
      pstmt.setTimestamp(7, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
      pstmt.setString(8, loggedInUserID) //AEND_PERS_NR
      pstmt.setTimestamp(9, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT   
      pstmt.execute()

     }catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   insSupplierMoq() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  insSupplierMoq() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    result

  } 

//To Update Supplier MOQ details in zb_avg_supplier_moq Table
def updSuppArtMoq(artNr:Int,varNr:Int,gebiNr:Int,suppNr:Int,moq:Float,loggedInUserID:String): Boolean =
  {
    val con = RootApp.datasource.getConnection()
    var result = true
    var cnt =0
    var pstmt: PreparedStatement = null
    try {   
         log.debug(" qryForUpdateSuppMoqDetails :=>" + qryForUpdateSuppMoqDetails)
         pstmt = con.prepareStatement(qryForUpdateSuppMoqDetails)
         
         pstmt.setFloat(1, moq)
         pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))//LETZ_AEND_DAT
         pstmt.setString(3, loggedInUserID)//AEND_PERS_NR
         pstmt.setInt(4, artNr)
         pstmt.setInt(5, varNr)
         pstmt.setInt(6, gebiNr) 
         pstmt.setInt(7, suppNr) 
         cnt = pstmt.executeUpdate()
         if (cnt <= 0){
           log.error("StkOrdGlue() =>   updSuppArtMoq() Update failed For Article:"+artNr+" Varient: "+varNr+" Gebi Number: "+gebiNr+" Supplier Number: "+suppNr+"")
           result = false
         }
         
      
    
    }catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   updSuppArtMoq() Update failed", sqlE)
        result = false
 
      }
      case e: Exception => {
        log.error("OICUDGlue() =>   updSuppArtMoq() Update failed", e)
        result = false
        
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    result
  }

  /**
   * BBXD order dist
   */
  def bbxdQtyDist(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      log.debug(" bbxdQtyUpd :=>" + bbxdQtyUpd)
      /* update the distribution in zb_bkz_verteilung which are matching with "NIGHT RUN"  data */
      pstmt = con.prepareStatement(bbxdQtyUpd)
      pstmt.setString(1, filterEnty.get.loggedInUserID)
      pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

      pstmt.setLong(3, execId)
      pstmt.setLong(4, execId)
      pstmt.execute()
      /*clear previously used pstmt and re-use it*/
      pstmt.clearParameters()

      /**
       * update the status in zb_import_ord_qty.status to "DONE" for which are already updated in zb_bkz_verteilung.akt_menge_1
       * so that remaining records will be used for raising a new BBXD order based on the given supplier
       */
      log.debug(" qry4UpdImpDataStatus :=>" + qry4UpdImpDataStatus)
      pstmt = con.prepareStatement(qry4UpdImpDataStatus)
      pstmt.setString(1, RootAppConstants.STATUS_UPDATED)
      pstmt.setLong(2, execId)
      pstmt.setLong(3, execId)
      pstmt.execute()

      /**Assign remaining qty for BBXD auto articles after assigning qty from available stock orders  */
      bbxdAutoQtyDist(execId, lbOIEnty.filter(ele => (ele.isBBXDAuto && ele.suppNo != None)), con)

      /* get  the list for  generating bbxd order which are not prepared by "NIGHT RUN" ,but supplier(s) are provided in the loading file */
      val lbGenOrds = getSupp4OrdGen(execId, lbOIEnty, con)

      /*Generate bbxd order/ distribution for the given list */
      bbxdOrdGen(execId, lbGenOrds, con)

      /* get  the list for  generating bbxd order articles which the supplier(s) are not provided in the loading file */
      val lbGenOrds4NoSupp = getBBXDOrdWithOutSupp(execId, lbOIEnty, con)

      /*Generate bbxd order/ distribution for the given list */
      if (lbGenOrds4NoSupp.size > 0) bbxdWithOutSuppOrdGen(execId, lbGenOrds4NoSupp, con)

      /*clear previously used pstmt and re-use it*/
      pstmt.clearParameters()

      val priceUpdArtList = lbOIEnty.filter(ele => ele.ordPrice != 0 && ele.suppNo.isDefined)
      if (!priceUpdArtList.isEmpty) updatePriceInfo4BBXD(priceUpdArtList, con)

      log.debug(" qry4StatusUpd :=>" + qry4StatusUpd)
      pstmt = con.prepareStatement(qry4StatusUpd)
      pstmt.setString(1, RootAppConstants.STATUS_DONE)
      pstmt.setLong(2, execId)

      pstmt.execute()

      /*To check if price maintained consistently*/
      if (lbOIEnty != null && !lbOIEnty.isEmpty)
        isPriceMaintainedCorrectly(lbOIEnty)

      /* Insert BBXD error records */
      val liErrArts = lbOIEnty.filter(_.liErrorCode.nonEmpty)
      (liErrArts.size > 0) match {
        case true => {
          log.info("Number of OMSD error articles:" + liErrArts.size)
          val insErrStatus = insErrInfo(execId, liErrArts)
          insErrStatus match { case 0 => log.info("Insert bbxd error articles operation is success"); case x => log.error("Insert bbxd error articles operation is failed with error code:" + x) }
        }
        case _ => log.info("No error records found")
      }

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   bbxdQtyDist() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  bbxdQtyDist() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  bbxdQtyUpd

  /*Get the suppliers to raise a new bbxd order */
  def getSupp4OrdGen(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): ListBuffer[FileuploadOIEntity] = {
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var lbBBXDOrdGen = new ListBuffer[FileuploadOIEntity]
    try {

      log.debug(" qryToGetSupp4BBXDOrd => " + qryToGetSupp4BBXDOrd)
      pstmt = con.prepareStatement(qryToGetSupp4BBXDOrd)
      pstmt.setString(1, RootAppConstants.STATUS_UPDATED)
      pstmt.setLong(2, execId)

      rs = pstmt.executeQuery()
      while (rs.next()) {

        lbOIEnty.foreach(artEle => {
          val avg = new ArtVarGeb(rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"))
          if (artEle.avg == avg
            && artEle.hier_lfd == rs.getInt("hierLfd")
            && artEle.delDay.compareTo(rs.getDate("delDay")) == 0
            && artEle.projID == rs.getLong("projId")
            && artEle.suppNo == Some(rs.getInt("suppNr")))
            lbBBXDOrdGen.append(artEle)
        })
      }
    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   getSupp4OrdGen() SQL operation is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  getSupp4OrdGen() operation is failed:", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()

    } //end of try
    lbBBXDOrdGen
  } // end of  getSupp4OrdGen  

  /**
   * Generate new bbxd order for each supplier which are in the loaded file but not prepared by "NIGHT RUN"
   */
  def bbxdOrdGen(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null

    try {
      val saFilterEnty = SASelFilterEntity(-1, "", filterEnty.get.puar, filterEnty.get.loadedDate, "", "1", false, false, "", "", "", "", "", "", "", null)
      val saGlue = new SACUDGlue(saFilterEnty)
      lbOIEnty.foreach(ele => {

        val artilceEnty = SAArticleEntity(ele.art, ele.variant, ele.gebi, ele.subSysNr, ele.projektartikelId, filterEnty.get.loadedDate, ele.delDay, ele.merchGrp)

        val saDcEnty = SADCEntity(ele.dcNr)
        saDcEnty.dcMoq_=(ele.dcMoq)
        saDcEnty.dcOrderFactor_=(ele.dcOrdFactor)

        val _stores = new ListBuffer[SAStoreEntity]()
        val saStore = SAStoreEntity(ele.sid, "", ele.hier_lfd)

        getMissingStoresForBBXDSuplr(ele, _stores, con)

        ele.isBBXDAuto match {
          case true  => { saStore.OIQty = (UFMUtils.getRounded2MOQNew(ele.qtyDeficit, ele.dcMoq, ele.dcOrdFactor)) }
          case false => { saStore.OIQty = (UFMUtils.getRounded2MOQNew(ele.ordQty, ele.dcMoq, ele.dcOrdFactor)) }
        }
        saStore.tid_=(ele.distTid)
        _stores.append(saStore)
        saDcEnty.stores.appendAll(_stores)

        saGlue.setOIFilterInfo(df.format(ele.delDay), ele.projID, filterEnty.get.loggedInUserID, ele.storeGroupID)
        /*Re-using SuppAssignement method to create new order for the given supplier */
        saGlue.prepareOrderForSuppliers(artilceEnty, saDcEnty, ele.suppNo.get, con)
      })

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   bbxdOrdGen() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  bbxdOrdGen() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  bbxdOrdGenerate  

  /**
   * Reset the existing BBXD supplier orders to ZERO
   */
  def resetBBXDQty(execId: Long, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    try {

      log.debug(" resetBBXDQtyQry :=>" + resetBBXDQtyQry)
      /* reset akt_menge to ZERO for the distribution in zb_bkz_verteilung  which are existing supplier records data */
      pstmt = con.prepareStatement(resetBBXDQtyQry)
      pstmt.setString(1, filterEnty.get.loggedInUserID)
      pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
      pstmt.setLong(3, execId)
      pstmt.execute()

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   resetBBXDQty() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  resetBBXDQty() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  bbxdQtyUpd

  /**
   * Reset the existing OM Stock Distributions orders to ZERO
   */
  def resetOMStockDistQty(execId: Long, con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    var pstmt1: PreparedStatement = null
    var rs: ResultSet = null
    try {

      log.debug(" getOMStockQtyDistInfoQry :=>" + getOMStockQtyDistInfoQry)
      pstmt = con.prepareStatement(getOMStockQtyDistInfoQry)
      pstmt.setLong(1, execId)
      rs = pstmt.executeQuery()

      while (rs.next()) {
        val tidLief = rs.getString("tid_lief")
        if (tidLief != null) {
          val proArtId = rs.getInt("proartNr")
          val tid = rs.getInt("tid")
          pstmt1 = con.prepareStatement(updateOMStockDistQry)
          pstmt1.setString(1, filterEnty.get.loggedInUserID)
          pstmt1.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
          pstmt1.setInt(3, tid)
          pstmt1.setInt(4, tidLief.toInt)
          pstmt1.setInt(5, proArtId)
          result = pstmt1.executeUpdate()
          if (result > 0) { qtyDist.updateRemQty(tidLief.toInt, proArtId, con, filterEnty.get.loggedInUserID) }
        }
      }

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   resetOMStockDistQty() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  resetOMStockDistQty() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (pstmt1 != null) pstmt1.close()

    } //end of try
    result
  } // end of  bbxdQtyUpd

  /**Get the articles to find suppliers to raise a bbxd order */
  def getBBXDOrdWithOutSupp(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): ListBuffer[FileuploadOIEntity] = {
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var lbBBXDOrdGen = new ListBuffer[FileuploadOIEntity]
    try {

      log.debug(" qryToGetBBXDOrdWithNoSupp => " + qryToGetBBXDOrdWithNoSupp)
      pstmt = con.prepareStatement(qryToGetBBXDOrdWithNoSupp)
      pstmt.setString(1, RootAppConstants.STATUS_UPDATED)
      pstmt.setLong(2, execId)

      rs = pstmt.executeQuery()
      while (rs.next()) {

        lbOIEnty.foreach(artEle => {
          val avg = new ArtVarGeb(rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"))
          if (artEle.avg == avg
            && artEle.hier_lfd == rs.getInt("hierLfd")
            && artEle.delDay.compareTo(rs.getDate("delDay")) == 0
            && artEle.projID == rs.getLong("projId")
            && (rs.getInt("suppNr") == 0 && artEle.suppNo == None))
            lbBBXDOrdGen.append(artEle)
        })
      }
    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   getBBXDOrdWithOutSupp() SQL operation is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  getBBXDOrdWithOutSupp() operation is failed:", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()

    } //end of try
    lbBBXDOrdGen
  } // end of  getBBXDOrdWithOutSupp  

  /**Assign remaining qty for bbxd auto article after assigning qty from stock orders  */
  def bbxdAutoQtyDist(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null

    try {
      lbOIEnty.foreach(ele => {
        pstmt = con.prepareStatement(updateBBXDAutoArtQry)
        pstmt.setString(1, filterEnty.get.loggedInUserID)
        pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
        pstmt.setFloat(3, UFMUtils.getRounded2MOQNew(ele.qtyDeficit, ele.dcMoq, ele.dcOrdFactor))
        pstmt.setDate(4, DateUtil.toSqlDate(ele.delDay))
        pstmt.setInt(5, ele.suppNo.get)
        pstmt.setLong(6, ele.dcNr)
        pstmt.setLong(7, ele.hier_lfd)
        pstmt.setLong(8, ele.projektartikelId)
        pstmt.setLong(9, ele.distTid)
        val res = pstmt.executeUpdate()
        pstmt.clearParameters()
        if (res > 0) {
          pstmt = con.prepareStatement(updateArtStatus)
          pstmt.setString(1, RootAppConstants.STATUS_UPDATED)
          pstmt.setLong(2, ele.projektartikelId)
          pstmt.setDate(3, DateUtil.toSqlDate(ele.delDay))
          pstmt.setInt(4, ele.suppNo.get)
          pstmt.setLong(5, ele.hier_lfd)
          pstmt.setLong(6, ele.distTid)
          pstmt.setLong(7, execId)
          pstmt.executeUpdate()
        }
      })

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   bbxdAutoQtyDist() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  bbxdAutoQtyDist() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()

    } //end of try
    result
  } // end of  bbxdAutoQtyDist  

  /**
   * Generate new bbxd order for each supplier which are in the loaded file but not prepared by "NIGHT RUN"
   */
  def bbxdWithOutSuppOrdGen(execId: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): Int = {
    var result = 0
    var stmt: CallableStatement = null
    var rs: java.sql.ResultSet = null

    try {
      log.debug(" Auto supplier assigne procedure  {call ZB500K01.auto_sa_for_file_upload(?,?,?,?,?,?,?,?,?,?,?,?,?)}")

      lbOIEnty.foreach(ele => {
        ((ele.isBBXDAuto && ele.qtyDeficit > 0) || (ele.isBBXD && ele.ordQty > 0)) match {
          case true => {
            val storeGroupId = if (ele.storeGroupID == null || ele.storeGroupID == "") 0 else ele.storeGroupID.toInt
            val ordQty = if (ele.isBBXDAuto) ele.qtyDeficit else ele.ordQty
            stmt = con.prepareCall("{call ZB500K01.auto_sa_for_file_upload(?,?,?,?,?,?,?,?,?,?,?,?,?)}")
            //set Input parameters
            stmt.setLong(1, ele.distTid) // store tid
            stmt.setLong(2, ele.projektartikelId) // project article id
            stmt.setLong(3, ele.dcNr) // DC number
            stmt.setLong(4, ele.hier_lfd) // store hief_lfd
            stmt.setLong(5, RootApp.vl_HierLfd) // SL hier_lfd.
            stmt.setBoolean(6, ele.isSplitAllowed) // Is Split allowed or not
            stmt.setInt(7, RootApp.baseOrdNum.toInt) // base order number
            stmt.setDate(8, DateUtil.toSqlDate(ele.delDay))
            stmt.registerOutParameter(9, java.sql.Types.FLOAT) // Return value
            stmt.setFloat(9, UFMUtils.getRounded2MOQNew(ordQty, ele.dcMoq, ele.dcOrdFactor)) // order quantity
            stmt.registerOutParameter(10, java.sql.Types.INTEGER) // Return value
            stmt.setInt(10, 000) // Error code
            stmt.setInt(11, storeGroupId) // store group Id
            if (ele.ordPrice == 0)
              stmt.setNull(12, java.sql.Types.INTEGER) // store group Id
            else
              stmt.setFloat(12, ele.ordPrice) // store group Id
            stmt.setString(13, UFMUtils.trim(filterEnty.get.loggedInUserID, 12)) // user Id
            // Execute the procedure call
            stmt.execute()
            val errorCode = stmt.getInt(10)
            if (errorCode != 000) {
              (ele.isBBXDAuto) match {
                case true  => { ele.liErrorCode.append(OIErrors.INV_REM_STOC_101); ele.liErrorCode.append(errorCode.toString) }
                case false => ele.liErrorCode.append(errorCode.toString)
              }
            }
          }
          case false =>
          /**Nothing to do*/
        }

      })
      /* Insert BBXD error records */
      /*val liErrArts = lbOIEnty.filter(_.liErrorCode.nonEmpty)
      (liErrArts.size > 0) match {
        case true => {
          log.info("Number of stas error articles:" + liErrArts.size)
          val insErrStatus = insErrInfo(execId, liErrArts)
          insErrStatus match { case 0 => log.info("Insert BBXD error articles operation is success"); case x => log.error("Insert BBXD error articles operation is failed with error code:" + x) }
        }
        case _ => log.info("No error records found")
      }*/

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   bbxdWithOutSuppOrdGen() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  bbxdWithOutSuppOrdGen() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (rs != null) rs.close()
      if (stmt != null) stmt.close()

    } //end of try
    result
  } // end of  bbxdWithOutSuppOrdGen  

  /**
   * Generate new bbxd order for each supplier which are in the loaded file but not prepared by "NIGHT RUN"
   */
  def updatePriceInfo4BBXD(lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): Int = {
    var result = 0
    var stmt: PreparedStatement = null

    try {
      log.debug(" updatePriceInfo4BBXD qry " + bbxdPriceUpdQry)
      stmt = con.prepareStatement(bbxdPriceUpdQry)

      lbOIEnty foreach (ele => {
        //set Input parameters
        stmt.setFloat(1, ele.ordPrice)
        stmt.setString(2, UFMUtils.trim(filterEnty.get.loggedInUserID, 12))
        stmt.setLong(3, ele.projektartikelId)
        stmt.setLong(4, ele.distTid)
        stmt.setDate(5, DateUtil.toSqlDate(ele.delDay))
        stmt.setLong(6, ele.dcNr)
        stmt.setLong(7, ele.suppNo.get)
        stmt.addBatch()
      })
      stmt.executeBatch()

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   updatePriceInfo4BBXD() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  updatePriceInfo4BBXD() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (stmt != null) stmt.close()

    } //end of try
    result
  } // end of  bbxdWithOutSuppOrdGen  

  /**Get the missing store list  to find suppliers to raise a bbxd order */
  def getMissingStoresForBBXDSuplr(FileuploadOIEntity: FileuploadOIEntity, _stores: ListBuffer[SAStoreEntity], con: Connection): ListBuffer[SAStoreEntity] = {
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {

      log.debug(" qryToMissingStoresForBBXDSuplr => " + qryToMissingStoresForBBXDSuplr)
      pstmt = con.prepareStatement(qryToMissingStoresForBBXDSuplr)
      pstmt.setDate(1, DateUtil.toSqlDate(FileuploadOIEntity.loadedDate))
      pstmt.setDate(2, DateUtil.toSqlDate(FileuploadOIEntity.delDay))
      pstmt.setLong(3, FileuploadOIEntity.projektartikelId)
      pstmt.setLong(4, FileuploadOIEntity.dcNr)
      pstmt.setLong(5, FileuploadOIEntity.hier_lfd)

      rs = pstmt.executeQuery()
      while (rs.next()) {
        val saStore = SAStoreEntity(rs.getInt("sid"), "", rs.getInt("hier_lfd"))
        saStore.tid_=(rs.getInt("tid"))
        _stores.append(saStore)

      }
    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   getMissingStoresForBBXDSuplr() SQL operation is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  getMissingStoresForBBXDSuplr() operation is failed:", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()

    } //end of try
    _stores
  } // end of  getMissingStoresForBBXDSuplr  

  /**
   * To insert header record into ZB_BESTELLUNG table and call the method to insert into child table ZB_LIEF_BESTELLUNG.
   */
  def createStockOrder(lbOIEnty: ListBuffer[FileuploadOIEntity], execId: Long, con: Connection): Int = {
    var result = 0
    var insertQuery: String = ""
    var pstmt: PreparedStatement = null
    var tidPstmt: PreparedStatement = null
    var ordNrPstmt: PreparedStatement = null
    var ordNrTidPstmt: PreparedStatement = null

    var TID = -1L
    var ordNr = -1L
    var execIdExisits: Boolean = false
    try {

      /* Get the required insert query to insert records in zb_bestellung */
      insertQuery = getInsertHeaderTabQuery
      pstmt = con.prepareStatement(insertQuery)

      /*
       * To get the parent tid
       */
      ordNrTidPstmt = con.prepareStatement(OrdNrTidQuery)

      log.debug(" getInsertHeaderTabQuery:" + insertQuery)

      val ordGroup = lbOIEnty.groupBy(ele => (ele.projID, ele.delDay, ele.suppNo, ele.dcNr))

      ordGroup.foreach(ele => {
        TID = -1L; ordNr = -1L
        val ordGroupEntity = ele._2.head
        val ordNrandTid = getOrdNrAndTid(ordGroupEntity, con, ordNrTidPstmt)
        var isOrdExist = false
        ordNrandTid._1 match {
          case true =>
            ordNr = ordNrandTid._2; TID = ordNrandTid._3; isOrdExist = true
          case false => {
            /** Get the TID  from the sequence  */
            TID = getTid(con)
            /** Get the Order Number  from the sequence  */
            ordNr = getOrdNr(con)
            log.debug("parentTID " + TID)
            log.debug("Order Number" + ordNr)

            // Assign the values and insert a record for each  header table 
            pstmt.setLong(1, TID) // ZB.TID
            pstmt.setLong(2, ordNr) // ZB.BESTELL_NR            
            pstmt.setDate(3, DateUtil.toSqlDate(ordGroupEntity.delDay)) // ZB.LIEFER_DAT
            pstmt.setInt(4, ordGroupEntity.suppNo.get) // ZB.LIEF_NR
            pstmt.setInt(5, ordGroupEntity.dcNr) // ZB.LAGER_LIEF_NR
            pstmt.setLong(6, ordGroupEntity.projID) //zb_bestellung.projekt_xd_id             
            pstmt.setInt(7, getProjectVlXdId(ordGroupEntity.projID, con)) //zb_bestellung.projekt_vl_xd_id
            //To set the maintenance fields 
            pstmt.setString(8, "FILESERVICE")
            pstmt.setTimestamp(9, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmt.setString(10, "FILESERVICE")
            pstmt.setTimestamp(11, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmt.setInt(12, puarId)
            pstmt.setInt(13, execId.toInt)
            //To execute the query to insert a record
            isOrdExist = (pstmt.executeUpdate() > 0)

          }
        }

        if (isOrdExist) {
          updateExecId(TID, ordNr, execId, con)
        }

        if (isOrdExist && TID != -1 && ordNr != -1) {
          /*
       * Insert or update the articles into zb_lief_bestellung table
       */
          insertArticleRecords(TID, ordNr, ele._2, con)
        }
        if(ordGroupEntity.isStockTypewithRemarks){
          insertRecordswithRemarks(ordNr ,ele._2, con)
        }
      })

    } catch {
      case sqlE: SQLException => {
        log.error("createStockOrder is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("createStockOrder is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (ordNrTidPstmt != null) ordNrTidPstmt.close()
    } //end of try
    result
  } //end of insertHeaderTabRecord

  /**
   * To insert or update the article record into child table ZB_LIEF_BESTELLUNG.
   */
  def insertArticleRecords(TID: Long, ordNr: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): Int = {
    var result = 0
    var insertOrdArtRecQuery = ""
    var inserOrdArtPstmt: PreparedStatement = null
    var updArtPstmt: PreparedStatement = null

    try {

      /* Get the required insert query to insert records in zb_lief_bestellung 
       * This table contains the article info , bestell_menge and price info
       * */

      insertOrdArtRecQuery = getInsertZLBTabQuery
      inserOrdArtPstmt = con.prepareStatement(insertOrdArtRecQuery)

      updArtPstmt = con.prepareStatement(updateQuery)

      log.debug(" getInsertZLBTabQuery:" + insertOrdArtRecQuery)
      log.debug(" updateQuery:" + updateQuery)

      /*
       * Looping each article and inserting into zb_lief_bestellung table
       */
      lbOIEnty.foreach(artEntity => {
        /*
             * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
             * if exists update the existing record else insert the new record.
             */
        val isArtRecExists = isRecExists(TID: Long, ordNr: Long, artEntity, con)
        val ordQty = UFMUtils.getRounded2MOQWithFactor(artEntity.ordQty, artEntity.suppMoq, artEntity.suppOrdFactor)
        isArtRecExists match {
          case true => {
            /*
           * Updating the order qty and price
           */
            updArtPstmt.setFloat(1, ordQty) // quantity update 
            if (artEntity.ordPrice == 0f) updArtPstmt.setNull(2, Types.NUMERIC)
            else updArtPstmt.setDouble(2, (artEntity.ordPrice).toDouble) // price update

            /* To set the maintenance fields */
            updArtPstmt.setString(3, "FILESERVICE")
            updArtPstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))

            /*
           * where Clause 
           */
            updArtPstmt.setInt(5, artEntity.art)
            updArtPstmt.setInt(6, artEntity.variant)
            updArtPstmt.setInt(7, artEntity.gebi)
            updArtPstmt.setLong(8, TID)

            /* To execute the query to update a record*/
            result = updArtPstmt.executeUpdate()
          }
          case false => {
            /*
          * If article is not added then only add the article for the same group of assorment,supp,dc,delday   
          */
            inserOrdArtPstmt.setLong(1, TID)
            inserOrdArtPstmt.setLong(2, ordNr)
            inserOrdArtPstmt.setInt(3, artEntity.art)
            inserOrdArtPstmt.setInt(4, artEntity.variant)
            inserOrdArtPstmt.setInt(5, artEntity.gebi)
            inserOrdArtPstmt.setInt(6, artEntity.subSysNr)
            inserOrdArtPstmt.setFloat(7, ordQty) // bestell_menge
            if (artEntity.ordPrice == 0f) inserOrdArtPstmt.setObject(8, null)
            else inserOrdArtPstmt.setDouble(8, (artEntity.ordPrice).toDouble) // price

            /* To set the maintenance fields */
            inserOrdArtPstmt.setString(9, "FILESERVICE")
            inserOrdArtPstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))
            inserOrdArtPstmt.setString(11, "FILESERVICE")
            inserOrdArtPstmt.setTimestamp(12, DateUtil.utilDateToSqlTimestamp(new Date()))
            inserOrdArtPstmt.setInt(13, artEntity.projektartikelId)

            inserOrdArtPstmt.addBatch()

          }
        }
        inserOrdArtPstmt.executeBatch()
      })

    } catch {
      case sqlE: SQLException => {
        log.error("insertArticleRecords operation is failed: ", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertArticleRecords operation is failed: ", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (inserOrdArtPstmt != null) inserOrdArtPstmt.close()
      if (updArtPstmt != null) updArtPstmt.close()
    } //end of try
    result
  } //end of insertHeaderTabRecord

  def insertRecordswithRemarks(ordNr: Long, lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    var updArtPstmt: PreparedStatement = null

    try {
       pstmt = con.prepareStatement(insertOrdArtRecQuery)

       updArtPstmt = con.prepareStatement(updateQuerywithRemarks)
      /*
       * Looping each article and inserting into ZB_UPLOAD_REMARKS table
       */
      lbOIEnty.foreach(artEntity => {
        /*
             * check if record exist for the ordNr,art,var and gebi combination in ZB_UPLOAD_REMARKS
             * if exists update the existing record else insert the new record.
             */
        val isArtRecExists = isRecExistsWithRemarks(ordNr: Long, artEntity, con)
        val ordQty = UFMUtils.getRounded2MOQWithFactor(artEntity.ordQty, artEntity.suppMoq, artEntity.suppOrdFactor)
        isArtRecExists match {
          case true => {
            /*
           * Updating the order qty and remarks
           */
            updArtPstmt.setFloat(1, ordQty) // quantity update 
            updArtPstmt.setString(2, artEntity.remarks)

            /* To set the maintenance fields */
            updArtPstmt.setString(3, RootAppConstants.FUSERVICE)
            updArtPstmt.setTimestamp(4, DateUtil.utilDateToSqlTimestamp(new Date()))
            updArtPstmt.setString(5, RootAppConstants.FUSERVICE)
            updArtPstmt.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date()))
            /*
           * where Clause 
           */
            updArtPstmt.setInt(7, artEntity.art)
            updArtPstmt.setInt(8, artEntity.variant)
            updArtPstmt.setInt(9, artEntity.gebi)
            updArtPstmt.setLong(10, ordNr)

            /* To execute the query to update a record*/
            result = updArtPstmt.executeUpdate()
          }
          case false => {
           
            pstmt.setLong(1, ordNr)
            pstmt.setInt(2, artEntity.art)
            pstmt.setInt(3, artEntity.variant)
            pstmt.setInt(4, artEntity.gebi)
            pstmt.setFloat(5, ordQty) // bestell_menge
            pstmt.setString(6,artEntity.remarks)
            

            /* To set the maintenance fields */
            pstmt.setString(7, RootAppConstants.FUSERVICE)
            pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date()))
            pstmt.setString(9, RootAppConstants.FUSERVICE)
            pstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date()))

            pstmt.addBatch()

          }
        }
        pstmt.executeBatch()
      })

    } catch {
      case sqlE: SQLException => {
        log.error("insertRecordswithRemarks operation is failed: ", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertRecordswithRemarks operation is failed: ", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (updArtPstmt != null) updArtPstmt.close()
    } //end of try
    result
  } //end of insertRecordswithRemarks
  
  
  def getBestellNr(con: Connection,artNr:Int,varNr:Int,gebiNr:Int,sid:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var puar=0
    try {
      pStmt = con.prepareStatement(qrygetBestellNr)
      log.info("qrygetBestellNr :" + qrygetBestellNr)
      pStmt.setInt(1,artNr)
      pStmt.setInt(2,varNr)
      pStmt.setInt(3,gebiNr)
      pStmt.setInt(4,sid)
      rs = pStmt.executeQuery()
      while (rs.next()) {
             
                 puar = rs.getInt("bestell_nr")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getBestellNr:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getBestellNr:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    puar
 }
   
  
  
    /*
  * check if record exist for the ordNr,art,var and gebi combination in ZB_UPLOAD_REMARKS
  */
  def isRecExistsWithRemarks(ordId: Long, art: FileuploadOIEntity, con: Connection): Boolean = {
    var result = false;
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(isRecExistQuerywithRemarks)
        pstmt.setLong(1, ordId)
        pstmt.setInt(2, art.art)
        pstmt.setInt(3, art.variant)
        pstmt.setInt(4, art.gebi)

        var rs = pstmt.executeQuery()
        while (rs.next()) {
          val cnt = rs.getInt("cnt")
          if (cnt > 0) result = true
        } //end of while  
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("isRecExistsWithRemarks is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("isRecExistsWithRemarks is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of isRecExistsWithRemarks
  
  def updateExecId(tid: Long, ordNr: Long, execId: Long, con: Connection): Int = {

    var result = 0
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(execIdUpdateQuery)
      pstmt.setLong(1, execId)
      pstmt.setLong(2, tid)
      pstmt.setLong(3, ordNr)
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("insertArticleRecords operation is failed: ", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertArticleRecords operation is failed: ", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  }

  def updateSoll(lbOIEnty: ListBuffer[FileuploadOIEntity], con: Connection): Int = {
    var result = 0
    var stmt: PreparedStatement = null

    try {
      log.debug(" updateSollmenge qry " + updateSollmengeQuery)
      stmt = con.prepareStatement(updateSollmengeQuery)

      lbOIEnty foreach (ele => {
        var ordqty1 = if (ele.dcOrdFactor && ele.ordQty > 0) (UFMUtils.getRounded2MOQNew(ele.ordQty.toFloat, ele.dcMoq, ele.dcOrdFactor)) else if (ele.ordQty > 0 && ele.ordQty < ele.dcMoq) ele.dcMoq else ele.ordQty.toFloat
        //set Input parameters
        stmt.setFloat(1, ordqty1)
        stmt.setString(2,RootAppConstants.FUSERVICE)
        stmt.setLong(3, ele.distTid)
        stmt.setInt(4, ele.art)
        stmt.setInt(5, ele.variant)
        stmt.setInt(6, ele.gebi)
        insertRecordswithRemarks(ele.distTid ,lbOIEnty, con)

        stmt.addBatch()
      })
      
      stmt.executeBatch()

    } catch {
      case sqlE: SQLException => {
        log.error("OICUDGlue() =>   updateSollmenge() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Exception => {
        log.error("OICUDGlue() =>  updateSollmenge() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (stmt != null) stmt.close()

    } //end of try
    result
  } // end of  bbxdWithOutSuppOrdGen 
  
  

  /**
   * To get the ordNr and  Tid    for the existing orders key
   */
  def getOrdNrAndTid(ordEntity: FileuploadOIEntity, con: Connection, pstmt: PreparedStatement): (Boolean, Long, Long) = {
    var TID = -1L
    var ordNr = -1L
    var isOrdExist = false
    try {

      pstmt.setInt(1, ordEntity.suppNo.get) // lief_nr
      pstmt.setInt(2, ordEntity.dcNr) //lager_lief_nr
      pstmt.setDate(3, DateUtil.toSqlDate(ordEntity.delDay)) //liefer_dat
      pstmt.setLong(4, ordEntity.projID) //projekt_xd_id
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        ordNr = rs.getLong("ordNr")
        TID = rs.getLong("tid")
        isOrdExist = true
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case e: Exception =>
        log.error("getOrdNrAndTid is failed", e)
        throw e
    }
    (isOrdExist, ordNr, TID)
  } //end of getOrdNrAndTid

  /**
   * pushes the article to existing DSD order or creates a new DSD order
   */
  def pushToDSD(delDate: Date, stHierLfd: Int, suppNo: Long, oiArtList: ListBuffer[FileuploadOIEntity], execId: Long): (ListBuffer[HashMap[String, String]], ListBuffer[HashMap[String, String]], ListBuffer[HashMap[String, String]]) = {
    var createdOrds = ListBuffer[HashMap[String, String]]()
    var updatedOrds = ListBuffer[HashMap[String, String]]()
    var failedOrds = ListBuffer[HashMap[String, String]]()
    val artToPush = ListBuffer[DSDOrdEntity]()
    val con = RootApp.datasource.getConnection()
    var result = 0
    try {
      /** To maintain the sync operation of a save in a single transaction */
      con.setAutoCommit(false)
      //val artToPush = DSDOrdEntity(selArt.artNr, selArt.desc, selArt.varNr, selArt.gebiNr, selArt.subSys, 0.0.toFloat, selArt.price, selArt.orderQuantity, 0, 0, "", 0, false, 0.0f) //price and orderQuantity
      //artToPush.projectArtId_=(selArt.proArtId)
      val dsdFLEnty = DSDOrdSelFilterEntity(RootApp.vl, filterEnty.get.puar, 0, "", " ", delDate, suppNo.toString, "", "", "", "","","")
      dsdFLEnty.vlHierLfd_=(RootApp.vl_HierLfd)
      /**set user name*/
      dsdFLEnty.userID_=(UFMUtils.trim(filterEnty.get.loggedInUserID, 12))
      val dsdGlue = new DSDOrdGlue(dsdFLEnty)
      oiArtList.foreach {
        art =>
          val ordqty1 = if (art.suppOrdFactor && art.ordQty > 0) (UFMUtils.getRounded2MOQNew(art.ordQty.toFloat, art.suppMoq, art.suppOrdFactor)) else if (art.ordQty > 0 && art.ordQty < art.suppMoq) art.suppMoq else art.ordQty.toFloat
          val entity = DSDOrdEntity(art.art, "", art.variant, art.gebi, art.subSysNr, 0.0.toFloat, art.ordPrice, ordqty1, 0, 0, "", 0, false, 0.0f) //price and orderQuantity 
          entity.projectArtId_=(art.projektartikelId)
          artToPush.+=(entity)
      }
      log.info("dsdGlue.filerEnty.tid:" + dsdGlue.filterEntity.tid)
      dsdGlue.filterEntity.sid_=(oiArtList.head.sid)
      dsdGlue.filterEntity.stHierLfd_=(oiArtList.head.hier_lfd)
      dsdGlue.filterEntity.supNo_=(suppNo.toString)
      dsdGlue.filterEntity.isAddParamExist_=(true)
      val dsdExistingArtList = getExistingDSDOrdInfo(puarId, oiArtList.head.hier_lfd, oiArtList.head.suppNo.get, delDate, con)
      artToPush.foreach(ele => {
        dsdExistingArtList.get(ele.avg) match {
          case Some(x) => {
            dsdGlue.filterEntity.tid_=(x._2)
            dsdGlue.filterEntity.orderNo_=(x._1.toString)
            ele.tid_=(x._2)
            ele.ordNo_=(x._1)
            ele.setChangeType(StateChangeType.UPDATE)
          }
          case None => ele.setChangeType(StateChangeType.ADD)
        }
      })
      val result = dsdGlue.doSync4SA(con, artToPush, false, true, execId)
      result._2 match {
        case RootAppConstants.DSD_ORD_CREATED => //createdOrds.+=(HashMap("suppNo" -> (supEnty.supplierNo + ""), "sid" -> (stEnty.sid + ""), "delDay" -> (delDate + ""), "ordNum" -> (result._1 + ""))) //createdOrds.+=(result._1)
        case RootAppConstants.DSD_ORD_UPDATED => //updatedOrds.+=(HashMap("suppNo" -> (supEnty.supplierNo + ""), "sid" -> (stEnty.sid + ""), "delDay" -> (delDate + ""), "ordNum" -> (result._1 + ""))) //updatedOrds.+=(result._1)
        case _                                => //failedOrds.+=(HashMap("suppNo" -> (supEnty.supplierNo + ""), "sid" -> (stEnty.sid + ""), "delDay" -> (delDate + ""), "ordNum" -> (result._1 + "")))
      }
      //commit the transaction

      if (con != null) con.commit()
    } catch {
      case sqlE: SQLException => {
        result = -1
        log.error("pushToDSD() SQL operation is failed for SA")
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        result = -1
        log.error("pushToDSD() operation is failed for SA")
        con.rollback()
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    (createdOrds, updatedOrds, failedOrds)
  }

  /**
   * Generate TID  for the table ZB_BESTELLUNG
   */
  def getTid(con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(newTIDQuery)
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("tid")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getTid is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getTid is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    } //end of try
    seq
  } //end of getTid

  /**
   * Generate new order number
   */
  def getOrdNr(con: Connection): Long = {
    var seq: Long = -1;
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(newOrdNrQuery)
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("ordNr")
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getOrdNr is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getOrdNr is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    } //end of try
    seq
  } //end of getOrdNr

  /**
   * To get the sales line id by giving project ID
   */
  def getProjectVlXdId(projXdId: Long, con: Connection): Int = {
    var result: Int = -1
    try {
      val pstmt = con.prepareStatement(sqlToFetchProjVlXdId)
      pstmt.setLong(1, projXdId)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        result = rs.getInt("PROJEKT_VL_XD_ID")
      } //end of while      
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Getting the project vl xd id failed for ga given proj xd id:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting the project vl xd id failed for ga given proj xd id:", e)
        throw e
      }
    } finally {
    } //end of try
    result
  } //end of getProjectVlXdId Id

  /*
  * check if record exist for the tid,ordNr,art,var and gebi combination in zb_lief_bestellung
  */
  def isRecExists(parentTID: Long, ordId: Long, art: FileuploadOIEntity, con: Connection): Boolean = {
    var result = false;
    var pstmt: PreparedStatement = null
    try {
      if (con != null) {
        pstmt = con.prepareStatement(isRecExistQuery)
        pstmt.setLong(1, parentTID)
        pstmt.setLong(2, ordId)
        pstmt.setInt(3, art.art)
        pstmt.setInt(4, art.variant)
        pstmt.setInt(5, art.gebi)

        var rs = pstmt.executeQuery()
        while (rs.next()) {
          val cnt = rs.getInt("cnt")
          if (cnt > 0) result = true
        } //end of while  
        if (rs != null) rs.close()
      }
    } catch {
      case sqlE: SQLException => {
        log.error("isRecExists is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("isRecExists is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try
    result
  } //end of isRecExists

  /**Get EksgId by using puar */
  def getEksgId(puar: Int): Int = {
    val con = RootApp.datasource.getConnection()
    val pStmt = con.prepareStatement("select eksg_xd_id from zb_eksg_xd where eksg = ?")
    var rs: ResultSet = null
    var eksgId = 0
    try {
      log.debug("getEksgId() : select eksg_xd_id from zb_eksg_xd where eksg =?")

      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        eksgId = rs.getInt("eksg_xd_id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getEksgId() operation is  failed:", sqlE)
        log.error(sqlE.getMessage(), sqlE)
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:", e)
        log.error(e.getMessage(), e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close
    } //end of finally
    eksgId
  } //end of getEksgId

  def getExistingDSDOrdInfo(puar: Int, stHierLfd: Int, suppNo: Long, delDate: Date, con: Connection): HashMap[ArtVarGeb, (Long, Int)] = {
    val pStmt = con.prepareStatement(getDsdOrdArticlesQry)
    var rs: ResultSet = null
    var artMap = HashMap[ArtVarGeb, (Long, Int)]()
    var eksgId = 0
    try {
      log.debug("getExistingDSDOrdInfo() : " + getDsdOrdArticlesQry)

      pStmt.setInt(1, puar)
      pStmt.setInt(2, stHierLfd)
      pStmt.setLong(3, suppNo)
      pStmt.setDate(4, DateUtil.toSqlDate(DateUtil.today))
      pStmt.setDate(5, DateUtil.toSqlDate(delDate))
      rs = pStmt.executeQuery()
      while (rs.next()) {
        var avg = ArtVarGeb(rs.getInt("artNo"), rs.getInt("varNo"), rs.getInt("gebiNr"))
        artMap.+=(avg -> (rs.getLong("ordNo"), rs.getInt("ord_tid")))
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getExistingDSDOrdInfo() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("getExistingDSDOrdInfo() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    artMap
  } //end of getExistingDSDOrdInfo

  /**
   * set the article information like article projID_ , projektartikelId_, subSysNr etc..from "In Memory Data"
   */
  def setArticleInfo(artMD: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity], enty: FileuploadOIEntity): Unit = {
    try {
      enty.projID_=((artMD.get(enty.avg).get.projId))
      enty.projektartikelId_=((artMD.get(enty.avg).get.projektartikelId))
      enty.subSysNr_=((artMD.get(enty.avg).get.subSysNr))
      enty.assortType_=((artMD.get(enty.avg).get.additionalArtInfo.assortType))
      enty.isSplitAllowed_=((artMD.get(enty.avg).get.additionalArtInfo.isSplitAllowed))
    } catch {
      case e: Throwable => {
        log.error("setArticleInfo  failed:", e)
        throw e
      }
    } finally {
    } //end of try
  } // end  setArticleInfo

  /**Set Supplier MOQ and Order factor for the Stock type records.*/
  def setMOQandFactorFun(lbIOEnty: ListBuffer[FileuploadOIEntity]) = {
    try {
      val res = setMOQandFactor(lbIOEnty)
    } catch {
      case e: Exception => {
        log.error("setMOQandFactor  failed:", e)
      }
    } finally {
    } //end of try
  }

  /*Get the distributin tid for the given store in the file */
  def setMOQandFactor(lbOIEnty: ListBuffer[FileuploadOIEntity]) = {
    val con = RootApp.datasource.getConnection()
    val utilGlue = new SAUtilGlue(con)
    val moqMap = HashMap[String, (Float, Boolean)]()
    try {

      lbOIEnty.filter(_.liErrorCode.isEmpty).foreach(oiEnty => {
        val key = oiEnty.avg + "#" + oiEnty.suppNo.get
        moqMap.contains(key) match {
          case true =>
            oiEnty.suppMoq_=(moqMap(key)._1); oiEnty.suppOrdFactor_=(moqMap(key)._2)
          case false => {
            val supMOQndFactor = utilGlue.getSuppMOQAndFactor(oiEnty.avg, oiEnty.suppNo.get)
            oiEnty.suppMoq_=(supMOQndFactor._1); oiEnty.suppOrdFactor_=(supMOQndFactor._2)
            moqMap.+=(key -> supMOQndFactor)
          }

        }

        moqMap.contains(key) match {
          case true =>
            oiEnty.dcMoq_=(moqMap(key)._1); oiEnty.dcOrdFactor_=(moqMap(key)._2)
          case false => {
            val dcMOQndFactor = utilGlue.getSuppMOQAndFactor(oiEnty.avg, oiEnty.dcNr)
            oiEnty.dcMoq_=(dcMOQndFactor._1); oiEnty.dcOrdFactor_=(dcMOQndFactor._2)
            moqMap.+=(key -> dcMOQndFactor)
          }

        }

      })

    } catch {
      case sqlE: SQLException => {
        log.error("OIReadGlue() =>   isDistExists() SQL operation is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OIReadGlue() =>  isDistExists() operation is failed:", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (utilGlue != null) utilGlue.closeStatements
      if (con != null) con.close()
    } //end of try
  } // end of  setInfo

  /**
   * to check correctness of given Article
   *
   */
  def isValidSID(oiEnty: FileuploadOIEntity, artInfoMap: scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity], mdResult: List[ArtDCStoreTreeEntity]): FileuploadOIEntity = {
    /*  get store info  */
    val storeMD = RootApp.proxyMD.getStoreInfoMap()
    var sid = 0
    if (oiEnty.processType == 5) {
      oiEnty.hier_lfd_=(CheckSidforDsd(oiEnty.sid, oiEnty.delDay))
      if (oiEnty.hier_lfd == 0) {
        sid = 0
      } else {
        sid = storeMD.get(oiEnty.hier_lfd).get.stNr
      }
    } else {
      /*get the list of article/dc/store relation for the each matching distributed article */
      val liSt4ArtDc = mdResult.filter(ele => ele.avg == oiEnty.avg && (artInfoMap.get(oiEnty.avg)) != None) // && ele.projId == artInfoMap.get(oiEnty.avg).get.projId)
      liSt4ArtDc.foreach(mdStEle => {
        if (storeMD.get(mdStEle.hierLfd).isDefined)
          (storeMD.get(mdStEle.hierLfd).get.stNr == oiEnty.sid) match {
            case true => {
              oiEnty.hier_lfd_=(mdStEle.hierLfd)
              oiEnty.dcNr_=(mdStEle.dcId)
              sid = storeMD.get(mdStEle.hierLfd).get.stNr
            }
            case false => /* do Nothing */
          }
      }) // end of liSt4ArtDc.foreach
    }
    if (sid == 0 && oiEnty.processType == 5) oiEnty.liErrorCode.append(OIErrors.INV_SID_018)
    else if (sid == 0 && oiEnty.processType == 4) oiEnty.liErrorCode.append(OIErrors.INV_ART_DEL_DATE_004)
    else if (sid == 0 && oiEnty.processType != 5) oiEnty.liErrorCode.append(OIErrors.INV_SID_006)
    oiEnty
  } //end of isValidSID

  /*valid hier_lfd for FileUpload for dsd from ZB_RT_BKZ_VIEW*/
  def CheckSidforDsd(sid: Int, Delday: Date) = {
    val hier_lfdQuery = "select hier_lfd from zb_rt_bkz2_view where bkz=? and  trunc(?) between gueltig_ab and gueltig_bis"
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var hier_lfd = 0
    try {
      pStmt = con.prepareStatement(hier_lfdQuery)
      pStmt.setInt(1, sid)
      pStmt.setDate(2, DateUtil.toSqlDate(Delday))
      rs = pStmt.executeQuery()
      while (rs.next()) {
        hier_lfd = rs.getInt("hier_lfd")
      }
    } catch {
      case sqlE: SQLException => {
        log.error("CheckSidforDsd() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("CheckSidforDsd() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    hier_lfd
  }

   def doSendOrderFunc (execId: Long, puar: Int) = {
        log.debug("DSD Ord send update triggered")
        try {
          var generEntities = FileuploadServiceGlue.getOIReadGlue(null).getEntities(execId, puar)
          val DSDOrders = generEntities.filter(_.ordTyp == RootAppConstants.DSD_TYP)
          val RUSHOrders = generEntities.filter(_.ordTyp == RootAppConstants.RUSU_TYP)
          val StockOrders = generEntities.filter(_.ordTyp == RootAppConstants.STOC_TYP)
          val StockDisOrders = FileuploadServiceGlue.getOIReadGlue(null).getStockDistEntities(execId, puar)

          if (StockDisOrders.size > 0) {
            try {
              StockDisOrders.groupBy(mele => (mele._4, mele._6)).foreach {
                ele =>
                  {
                    val orders = ele._2.filter(_._1 > 0).map(ele => (ele._1, ele._2, ele._10))
                    result1 = FileuploadServiceGlue.getOIFileUploadExportHandler(filterEnty.get).doSetEPR4Export(orders)
                    result2 = FileuploadServiceGlue.getOIFileUploadExportHandler(filterEnty.get).doIns2Steuerung(ele._1._2, ele._1._1)
                    if (result1 != 0 || result2 != 0)
                      result = 1
                  }
              }
              /*if (result != 0) {
                msg.+=(ms.getKeyVal("omsdArtExportFailed"))
                messages._2.++=(msg)
              } else {
                msg.+=(ms.getKeyVal("omsdArtExportSuccess"))
                messages._2.++=(msg)
              }*/
            } catch {
              case e: Exception => log.error("Error occured in  exporting StockDistribution Orders  in FileUpload ", e)
            }
          }
          if (RUSHOrders.size > 0) {
            try {
              RUSHOrders.toList.groupBy(ele => (ele.delDay, ele.suppNo, ele.projId)).foreach {
                ele =>
                  {
                    var ordList = ele._2.map(_.ordNo)
                    log.debug("File Upload export for Rush order  triggered")
                    val res = FileuploadServiceGlue.getOIFileUploadExportHandler(filterEnty.get).doExportOrders(RootAppConstants.RUSH_TYP, ele._2.head.ordDay, ele._2.head.delDay, ele._2.head.suppNo, ele._2.head.sid, ordList, ele._2.head.puar, ele._2.head.projId, ele._2.head.dcDeldate)
                    if (res._1 != 0) result = res._1
                   // messages._2.++=(res._2)
                  }
              }
            } // end of try
            catch {
              case e: Exception => log.error("Error occured in  exporting RushOrders in FileUpload ", e)
            }
          }
          if (StockOrders.size > 0) {
            try {
              StockOrders.toList.groupBy(_.delDay).foreach {
                ele =>
                  {
                    var ordList = ele._2.map(_.ordNo)
                    log.debug("File Upload export for stoc order  triggered")
                    val res = FileuploadServiceGlue.getOIFileUploadExportHandler(filterEnty.get).doExportOrders(RootAppConstants.STOC_TYP, ele._2.head.ordDay, ele._2.head.delDay, ele._2.head.suppNo, ele._2.head.sid, ordList, ele._2.head.puar)
                    if (res._1 != 0) result = res._1
                   // messages._2.++=(res._2)
                  }
              }
            } //end of try
            catch {
              case e: Exception => log.error("Error occured in  exporting StockOrders   in FileUpload", e)
            }
          }
          if (DSDOrders.size > 0) {
            try {
              DSDOrders.toList.groupBy(ele => (ele.delDay, ele.sid, ele.suppNo)).foreach {
                ele =>
                  {
                    log.debug("File Upload export for DSD order  triggered")
                    val res = FileuploadServiceGlue.getOIFileUploadExportHandler(filterEnty.get).doExportOrders(RootAppConstants.DSD_TYP, ele._2.head.ordDay, ele._1._1, ele._1._3, ele._1._2, List(ele._2.head.ordNo), ele._2.head.puar)
                    if (res._1 != 0) result = res._1
                   // messages._2.++=(res._2)
                  }
              }
            } // end of try
            catch {
              case e: Exception => log.error("Error occured in  exporting DSDOrders in FileUpload  ", e)
            }

          }
          try {
          /*  messages._1 match {
              case 0 => {
                /**Handling EdI messages */
                messages._2.filter(ele => (ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach(ms.showInfo(_, target))
                messages._2.filterNot(ele => (ele == RootAppConstants.EDI_EXPORT_DONE || ele == RootAppConstants.VTO_EXPORT_DONE)).foreach(ms.showInfoMsg(_, target))
                if (!((messages._2.contains("Export to MDLS failed! Technical message: ") || messages._2.contains("Export to store failed! Technical message:")) || messages._2.contains("Export to MMS CB failed! Technical message:") || messages._2.contains("Export error file transfer for EDI") || messages._2.contains("Export error file transfer for VTO") || (messages._2.contains("Export error file transfer for EDI") || messages._2.contains("Export error file transfer for VTO") || messages._2.contains("Export to Store not successfully processed") || (messages._2.contains("The DSD export was not successful")) || (messages._2.contains("Export to Store not successfully processed")) || messages._2.contains("Email sending is faild for the supplier because Email address is not found!") || messages._2.contains("FAX sending is faild for the supplier") || (messages._2.contains("The DSD export was not successful")))))
                  projectEntity.isSendBtnEnable = (false)
              }
              case -1 => { ms.showInfoMsg("Send Order processes Aborted ", target); messages._2.foreach(ms.showInfoMsg(_, target)) }
              case _  => log.info("No matching condition :" + messages)
            }*/
          } //end of try
          catch {
            case e: Exception => log.error("Error occured while attaching messages in FileUpload  ", e)
          }
          
        } catch {
          case e: Exception => log.error("error occured while processing doSenderFun in FileUpload", e)
        }
      }
   
   
  /// SQL Queries ///

  val qry4InsFileLoadInfo = """
          insert into zb_upload_info ( EXEC_ID                       
                                      ,FILE_NAME                      
                                      ,EKSG                           
                                      ,START_DAT                     
                          ,END_DAT
                                      ,STATUS                         
                                      ,ERST_PERS_NR                   
                                      ,ERST_DAT                       
                                      ,AEND_PERS_NR                   
                                      ,LETZ_AEND_DAT 
                                      ,os_check                 
                                      ) values ( 
                                                   ?    --EXEC_ID 
                                                  ,?     --FILE_NAME 
                                                  ,?      -- EKSG
                                                  ,?      -- START_DAT 
                                ,?      -- END_DAT
                                                  ,?      -- STATUS
                                                  ,?      -- ERST_PERS_NR
                                                  ,?      -- ERST_DAT
                                                  ,?      -- AEND_PERS_NR
                                                  ,?      -- LETZ_AEND_DAT    
                                                  ,?      --os_check
                                                  
                                                  )    
    """

  val qry4InsErrInfo = """
          insert into zb_upload_error_log 
          (
          EXEC_ID                        
          ,ART_NR                        
          ,VAR                           
          ,GEBI_NR                       
          ,SID    
            ,LIEFER_DAT
            ,LIEF_NR
          ,PROJEKTARTIKEL_XD_ID          
          ,ERROR_CODE                    
          ,process_type
          ,LAGER_LIEF_NR                    
          )
          values 
          (
           ? --EXEC_ID                        
          ,?--ART_NR                        
          ,?-- VAR                           
          ,?-- GEBI_NR                       
          ,?-- SID     
          ,?-- LIEFER_DAT     
          ,?-- LIEF_NR     
          ,?-- PROJEKTARTIKEL_XD_ID          
          ,?--ERROR_CODE  
          ,?--process_type
          ,?--LAGER_LIEF_NR   
          
          )    
    """

  val qry4InsDataInfo = """
                insert into zb_upload_ord_qty ( 
               exec_id                        
              ,art_nr                         
              ,var                            
              ,gebi_nr  
                ,subsys_art_nr
              ,hier_lfd                       
              ,ord_qty                        
              ,projekt_xd_id                  
              ,liefer_dat                     
              ,lief_nr                        
              ,lager_lief_nr                  
              ,projektartikel_xd_id           
              ,status 
                ,dist_tid
                ,ek_preis_eur
                ,process_type
                ,OS_CHECK
              ) 
              
              values  (
                ?
               ,?
               ,?
               ,?
                 ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
              , null
                ,?
                ,?
                ,?
                ,?
              )

  """

  val qryUpdFileLoadInfo = """ update zb_upload_info set status = ? where exec_id = ? """
  
  
  val qry4InsertPriceUploadFinal = """
               insert into zb_avg_supplier_price (             
                ART_NR                
               ,VAR                    
               ,GEBI_NR                
               ,LIEF_NR              
               ,PRICE                              
               ,ERST_PERS_NR   
               ,ERST_DAT               
               ,AEND_PERS_NR  
               ,LETZ_AEND_DAT 
               
               )
               
                 values  (
                ?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               
               )  
  
  
  
  """
  
   val qryForUpdateArtPriceDetails = """
    update zb_avg_supplier_price set PRICE=?,letz_aend_dat=?,aend_pers_nr=?
                  where ART_NR = ? 
                  and VAR = ?
                  and GEBI_NR =?
                  and LIEF_NR = ?
   """
  
  val qry4InsDateChangeDataInfo = """
                insert into zb_upload_ord_qty ( 
               exec_id                        
              ,art_nr                         
              ,var                            
              ,gebi_nr  
                ,subsys_art_nr
              ,hier_lfd                       
              ,ord_qty                        
              ,projekt_xd_id                  
              ,liefer_dat                     
              ,lief_nr                        
              ,lager_lief_nr                  
              ,projektartikel_xd_id           
              ,status 
                ,dist_tid
                ,ek_preis_eur
                ,process_type
                ,CALC_LIEFER_DAT
                ,os_liefer_dat
                ,OS_CHECK 
                ,DC_LIEFER_DAT 
                
              ) 
              
              values  (
                ?
               ,?
               ,?
               ,?
                 ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
              , null
                ,?
                ,?
                ,?
                ,?
                ,?
                ,?
                ,?
              )

  """

  val bbxdQtyUpd = """
                                         UPDATE zb_bkz_verteilung a
                                                                                     SET     aend_pers_nr= ? , letz_aend_dat = ? , akt_menge_1 =
                                                                                            (SELECT zb500k01.calcqty4moqmultiple (im.ord_qty,
                                                                                                                                  a.miab_menge,
                                                                                                                                  a.vielfach_kz
                                                                                                                                 )
                                                                                               FROM zb_bestellung o,
                                                                                                    zb_bestellung d,
                                                                                                    zb_upload_ord_qty im,
                                                                                                                zb_projekte_xd p
                                                                                              WHERE 1 = 1
                                                                                                AND o.tid = a.tid_lief
                                                                                                AND d.tid = a.tid
                                                                                                AND d.bestell_typ =  '""" + BBST_TYP + """' 
                                                                                                AND o.bestell_typ = '""" + BBSU_TYP + """'
                                                                                                AND o.bestell_status = '""" + STATUS_NEW + """'
                                                                                                AND o.bestell_dat = TRUNC (SYSDATE)
                                                                                                AND d.liefer_dat = im.liefer_dat
                                                                                                AND im.lief_nr   = o.lief_nr
                                                                                                AND im.lager_lief_nr = o.lager_lief_nr
                                                                                                AND im.hier_lfd = d.hier_lfd
                                                                                                AND im.projektartikel_xd_id = a.projektartikel_xd_id
                                                                                                AND im.projekt_xd_id = p.projekt_xd_id
                                                                                                AND p.kz_sortiment_typ in (0,3,4)
                                                                                                AND a.tid = im.dist_tid
                                      AND im.process_type in (0,6)
                                                                                                and rownum =1
                                                                                                AND im.exec_id = ?)
                                                                                  WHERE 1 = 1
                                                                                     AND EXISTS (
                                                                                            SELECT im.ord_qty
                                                                                              FROM zb_bestellung o,
                                                                                                   zb_bestellung d,
                                                                                                   zb_upload_ord_qty im,
                                                                                                                zb_projekte_xd p
                                                                                             WHERE 1 = 1
                                                                                               AND o.tid = a.tid_lief
                                                                                               AND d.tid = a.tid
                                                                                               AND d.bestell_typ = '""" + BBST_TYP + """' 
                                                                                               AND o.bestell_typ = '""" + BBSU_TYP + """'  
                                                                                               AND o.bestell_status = '""" + STATUS_NEW + """'
                                                                                               AND o.bestell_dat = TRUNC (SYSDATE)
                                                                                               AND d.liefer_dat = im.liefer_dat
                                                                                               AND im.lief_nr = o.lief_nr
                                                                                               AND im.lager_lief_nr = o.lager_lief_nr
                                                                                               AND im.hier_lfd = d.hier_lfd
                                                                                               AND im.projektartikel_xd_id = a.projektartikel_xd_id
                                                                                               AND im.projekt_xd_id = p.projekt_xd_id
                                                                                               AND p.kz_sortiment_typ in(0,3,4)
                                     AND im.process_type in (0,6)
                                                                                               AND a.tid = im.dist_tid
                                                                                               AND im.exec_id = ?)

  """

  val qry4UpdImpDataStatus = """
    
          update    zb_upload_ord_qty im set status = ?
          WHERE 1=1 
          and im.lief_nr || im.hier_lfd  ||im.projektartikel_xd_id ||im.lager_lief_nr||trim( to_char(im.liefer_dat,'ddmmyyyy')) IN
          
          (
          select o.lief_nr || d.hier_lfd  ||zbv.projektartikel_xd_id ||o.lager_lief_nr||trim( to_char(d.liefer_dat,'ddmmyyyy'))  from  
          zb_bestellung o 
          ,zb_bestellung d
          ,zb_bkz_verteilung zbv
            ,zb_projekte_xd p
          where 1=1 
          and o.tid= zbv.tid_lief
          and d.tid = zbv.tid 
          and d.bestell_typ= '""" + BBST_TYP + """' 
          and o.bestell_typ= '""" + BBSU_TYP + """'  
          and o.bestell_status= '""" + STATUS_NEW + """'
          and o.bestell_dat = trunc(sysdate)
            and d.liefer_dat = im.liefer_dat
          and im.lief_nr =o.lief_nr
          and im.lager_lief_nr=o.lager_lief_nr
          and im.hier_lfd= d.hier_lfd
          and im.projektartikel_xd_id =zbv.projektartikel_xd_id
          AND im.projekt_xd_id = p.projekt_xd_id
          AND p.kz_sortiment_typ in (0,3,4)
          AND im.process_type in (0,6)
            and im.exec_id = ?
            )
            and im.exec_id = ?
            
          """

  val qry4StatusUpd = """
              update    zb_upload_ord_qty  set status = ?
              where 1=1 
              and exec_id = ?
   
   """

  val qryToGetSupp4BBXDOrd = """
            select 
               art_nr artNr
              ,var varNr
              ,gebi_nr gebiNr
              ,hier_lfd hierLfd
              ,ord_qty ordQty
              ,projekt_xd_id projId
              ,liefer_dat delDay
              ,lief_nr suppNr
              ,lager_lief_nr dcNr
              ,projektartikel_xd_id projectArtId
              ,status status
                ,dist_tid as distTid
                ,subsys_art_nr  subSysNr
              from zb_upload_ord_qty 
              where 1=1 
                and    nvl( status ,'EMPTY' ) != ?
                and lief_nr is not null
                AND process_type in (0,6) 
              and exec_id = ?
      
      """

  val qryToGetBBXDOrdWithNoSupp = """
            select 
               art_nr artNr
              ,var varNr
              ,gebi_nr gebiNr
              ,hier_lfd hierLfd
              ,ord_qty ordQty
              ,a.projekt_xd_id projId
              ,liefer_dat delDay
              ,lief_nr suppNr
              ,lager_lief_nr dcNr
              ,projektartikel_xd_id projectArtId
              ,a.status status
                ,dist_tid as distTid
                ,subsys_art_nr  subSysNr
              from zb_upload_ord_qty a,
                  zb_projekte_xd p
              where 1=1 
                and    nvl( a.status ,'EMPTY' ) != ?
                and a.lief_nr is  null 
                AND a.projekt_xd_id = p.projekt_xd_id
                AND a.process_type in (0,6)
                      AND p.kz_sortiment_typ in( 0,1,3,4)
              and exec_id = ?
      
      """

  val qry4UpdFileLoadStatus = """
            update zb_upload_info set  status = ?,end_dat =? 
            where 1=1 
            and exec_id = ?      
      """

  val resetBBXDQtyQry = """
            UPDATE zb_bkz_verteilung a
                           SET     aend_pers_nr= ? , letz_aend_dat = ? , akt_menge_1 = 0
                                WHERE (a.tid, a.tid_lief, a.projektartikel_xd_id) in 
                                  (SELECT  d.tid, o.tid,im.projektartikel_xd_id
                                     FROM zb_bestellung o,
                                          zb_bestellung d,
                                          zb_upload_ord_qty im,
                                    zb_projekte_xd p
                                    WHERE 1 = 1
                                      AND o.tid = a.tid_lief
                                      AND d.tid = a.tid
                                      AND d.bestell_typ =  '""" + BBST_TYP + """' 
                                      AND o.bestell_typ = '""" + BBSU_TYP + """'
                                      AND o.bestell_status = '""" + STATUS_NEW + """'
                                      AND o.bestell_dat = TRUNC (SYSDATE)
                                      AND d.liefer_dat = im.liefer_dat
                                     -- AND im.lief_nr   = o.lief_nr
                                      AND im.lager_lief_nr = o.lager_lief_nr
                                      AND im.hier_lfd = d.hier_lfd
                                      AND im.projektartikel_xd_id = a.projektartikel_xd_id
                                      AND im.projekt_xd_id = p.projekt_xd_id
                                                              AND p.kz_sortiment_typ not in(2)
                                      AND a.tid = im.dist_tid
                                      AND im.process_type in (0,6)
                                     -- and rownum =1
                                      AND im.exec_id = ?)
                                      """
  val updateBBXDAutoArtQry = """
            UPDATE zb_bkz_verteilung a
                           SET     aend_pers_nr= ? , letz_aend_dat = ? , akt_menge_1 = ?
                             WHERE (a.tid, a.tid_lief, a.projektartikel_xd_id) in
                                  ( select d.tid, o.tid, a.projektartikel_xd_id
                                             FROM zb_bestellung o,
                                                  zb_bestellung d   
                                            WHERE 1 = 1
                                              AND o.tid = a.tid_lief
                                              AND d.tid = a.tid
                                              AND d.bestell_typ =  '""" + BBST_TYP + """' 
                                              AND o.bestell_typ = '""" + BBSU_TYP + """'
                                              AND o.bestell_status = '""" + STATUS_NEW + """'
                                              AND o.bestell_dat = TRUNC (SYSDATE)
                                              AND d.liefer_dat = ?
                                              AND  o.lief_nr = ?
                                              AND  o.lager_lief_nr = ?
                                              AND  d.hier_lfd =?
                                              AND  a.projektartikel_xd_id = ?
                                              AND  a.tid = ?)
    """

  val updateOMStockDistQry = """
            UPDATE zb_bkz_verteilung a
                           SET     aend_pers_nr= ? , letz_aend_dat = ? , akt_menge_1 = 0
                             WHERE a.tid = ?
                             and  a.tid_lief = ?
                             and a.projektartikel_xd_id = ?
                             and status_export_store = 'NEW' 
                             and status_export_mdls = 'NEW'
                             
    """

  val updateOMBBXD_RUSHDistQry = """
            UPDATE zb_bkz_verteilung a
                           SET     aend_pers_nr= ? , letz_aend_dat = ? , akt_menge_1 = 0
                             WHERE a.tid = ?
                             and  a.tid_lief = ?
                             and a.projektartikel_xd_id = ?
                             and status_export_store = 'NEW' 
                             and status_export_mdls = 'NEW'
                             
    """

  val getOMStockQtyDistInfoQry = """SELECT  distinct sa.tid, sa.tid_lief,sa.projektartikel_xd_id proartNr,akt_menge_1
  FROM zb_bestellung s, zb_bkz_verteilung sa, zb_upload_ord_qty fu
 WHERE s.tid = sa.tid 
   AND s.bestell_dat = trunc(sysdate)
   and s.bestell_typ = 'PRED'
   and s.liefer_dat = fu.liefer_dat
   and sa.status_export_store = 'NEW' 
   and sa.status_export_mdls = 'NEW'
   and sa.projektartikel_xd_id = fu.projektartikel_xd_id
   and s.hier_lfd= fu.hier_lfd
   and s.projekt_xd_id = fu.projekt_xd_id
   and sa.akt_menge_1 > 0
   and fu.exec_id = ?"""

  val getOMBBXD_RUSHDistInfoQry = """SELECT  distinct sa.tid, sa.tid_lief,sa.projektartikel_xd_id proartNr,akt_menge_1
  FROM zb_bestellung s, zb_bkz_verteilung sa, zb_upload_ord_qty fu
 WHERE s.tid = sa.tid 
   AND s.bestell_dat = trunc(sysdate)
   and s.bestell_typ = 'RUST'
   and s.liefer_dat = fu.liefer_dat
   and sa.status_export_store = 'NEW' 
   and sa.status_export_mdls = 'NEW'
   and sa.projektartikel_xd_id = fu.projektartikel_xd_id
   and s.hier_lfd= fu.hier_lfd
   and s.projekt_xd_id = fu.projekt_xd_id
   and sa.akt_menge_1 > 0
   and fu.exec_id = ?"""

  val updateArtStatus = """
          update    zb_upload_ord_qty  set status = ?
              where 1=1
                      and projektartikel_xd_id =?
                      and liefer_dat = trunc(?)
                      and lief_nr = ?
                and hier_lfd = ?
                and dist_tid = ?
                  and exec_id = ?
    """

  val qryToMissingStoresForBBXDSuplr = """
            SELECT distinct s.hier_lfd hier_lfd, zbv.tid tid, str.bkz sid
              FROM zb_bestellung s,  zb_bkz_verteilung zbv , zb_rt_bkz2_view str
             WHERE 1=1
             and zbv.tid = s.tid
             and s.hier_lfd=str.hier_lfd
             and s.bestell_dat = trunc(?) 
             and s.liefer_dat = trunc(?)
             and s.bestell_typ= '""" + BBST_TYP + """' 
             and zbv.projektartikel_xd_id = ?
             and s.lager_lief_nr = ?
             and s.hier_lfd  not in (?)
             order by s.hier_lfd
      
      """

  def getInsertHeaderTabQuery: String = {
    var insertPredQuery = """
      insert into ZB_BESTELLUNG(tid,                                                               
          BESTELL_NR,                                                                      
          BESTELL_TYP,                                                                     
          BESTELL_DAT ,                                                                    
          LIEFER_DAT,                                                                      
          ERSTE_ZWEITE_LIEF_KZ,                                                            
          LIEF_NR,                                                                         
          LAGER_LIEF_NR,                                                                   
          STATUS ,                                                                         
          BESTELL_STATUS ,                                                                 
          BESTELL_ART,                                                                     
          PROJEKT_XD_ID,                                                                   
          PROJEKT_VL_XD_ID  ,                                                              
          HIER_LFD   ,                                                                     
          HIER_LFD_VL  ,                                                                   
          ZEITPUNKT_MARKT_IMPORT,                                                          
          LIEFER_DAT_NAECHST,                                                              
          LIEF_DAT_NAECHST_MARKT_ABW ,                                                     
          FAX_STATUS ,                                                                     
          KOMMENTAR ,                                                                       
          ERST_PERS_NR ,                                                                   
          ERST_DAT   ,                                                                     
          AEND_PERS_NR ,                                                                   
          LETZ_AEND_DAT ,
        EKSG_XD_ID ,
      MARKT_BESTELL_XD_ID
      
      ) values(
       ?      --  TID          1
        ,?      --  BESTELL_NR   2                                                        
        ,'STOC'     --  BESTELL_TYP                                                         
        ,trunc(sysdate) --  BESTELL_DAT                                                        
        ,?          --  LIEFER_DAT   3                                                       
        ,null       --  ERSTE_ZWEITE_LIEF_KZ                                               
        ,?          --  LIEF_NR    4                                                     
        ,?          --  LAGER_LIEF_NR    5                                                  
        ,'INITIAL'  --  STATUS                                                             
        ,'NEW'       --  BESTELL_STATUS                                                     
        ,null       --  BESTELL_ART
        ,?          --  PROJEKT_XD_ID    6                                                     
        ,?          --  PROJEKT_VL_XD_ID 7                                                       
        ,null       --  HIER_LFD    (store id)                                              
        ,null       --  HIER_LFD_VL                                                        
        ,null       --  ZEITPUNKT_MARKT_IMPORT                                             
        ,null       --  LIEFER_DAT_NAECHST                                                 
        ,null       --  LIEF_DAT_NAECHST_MARKT_ABW                                         
        ,null       --  FAX_STATUS                                                         
        ,null       --  KOMMENTAR                                                          
        ,?          --  ERST_PERS_NR  8                                                        
        ,?          --  ERST_DAT      9                                                       
        ,?          --  AEND_PERS_NR  10                                                       
        ,?         --  LETZ_AEND_DAT 11
    ,?         --  EKSG_XD_ID  12
        ,?         --  MARKT_BESTELL_XD_ID 13
        )
     """
    insertPredQuery
  } //end of getInsertSTASQuery

  /**
   * Query to insert a new STOC order record into zb_lief_bestellung (  chiled  record)
   */
  def getInsertZLBTabQuery: String = {
    var insertPredQuery = """
        insert into zb_lief_bestellung                                  
        (                                                               
        TID                            ,                                
        BESTELL_NR                     ,                                
        BESTELL_TYP                    ,                                
        ART_NR                         ,                                
        VAR                            ,                                
        GEBI_NR                        ,                                
        SUBSYS_ART_NR                  ,                                
        SOLL_MENGE                     ,                                
        BESTELL_MENGE                  ,                                
        EK_PREIS_EUR                   ,                                
        EK_PREIS_UKZ                   ,                                
        EK_PREIS                       ,                                
        LIEFER_MENGE                   ,                                
        ERST_PERS_NR                   ,                                
        ERST_DAT                       ,                                
        AEND_PERS_NR                   ,                                
        LETZ_AEND_DAT                  ,                                
        VERTEILTE_MENGE                ,                                
        ARTIKEL_STATUS                 ,                                
        PERS_NR_SPERR                  ,                                
        BESTELL_MENGE_LETZT            ,                                
        EK_PREIS_EUR_LETZT             ,                                
        VORBEST_XD_ID                  ,                                
        VORBEST_ART_XD_ID              ,                                
        PROJEKTARTIKEL_XD_ID           ,                                
        MARKT_BEST_LIEF_XD_ID          ,                                
        MARKT_BESTELL_ART_XD_ID        ,                                
        MARKT_BEST_LIEF_ART_XD_ID      ,                                
        MARKT_BESTELL_ART_LIEF_XD_ID   ,                                
        BESTELLUNG_XD_ID                                               
        )                                                               
        values                                                          
        (                                                               
           ?                  ---TID          1                          
          ,?                  ---BESTELL_NR   2                          
          ,'STOC'                     ---BESTELL_TYP                    
          ,?                  ---ART_NR      3                            
          ,?                  ---VAR          4                          
          ,?                  ---GEBI_NR       5                          
          ,?                  ---SUBSYS_ART_NR   6                       
          ,null                   ---SOLL_MENGE                             
            ,?                  ---BESTELL_MENGE   7                     
          ,?                  ---EK_PREIS_EUR     8                      
            ,null               ---EK_PREIS_UKZ                         
          ,null               ---EK_PREIS                               
            ,null               ---LIEFER_MENGE                         
          ,?                  ---ERST_PERS_NR    9                       
          ,?                  ---ERST_DAT         10                      
          ,?                  ---AEND_PERS_NR       11                    
          ,?                  ---LETZ_AEND_DAT       12                   
          ,0                    ---VERTEILTE_MENGE                        
          ,null               ---ARTIKEL_STATUS                         
          ,null               ---PERS_NR_SPERR                          
          ,null               ---BESTELL_MENGE_LETZT                    
          ,null               ---EK_PREIS_EUR_LETZT                     
          ,null               ---VORBEST_XD_ID                          
          ,null               ---VORBEST_ART_XD_ID                      
          ,?                  ---PROJEKTARTIKEL_XD_ID 13                  
          ,null               ---MARKT_BEST_LIEF_XD_ID                  
          ,null               ---MARKT_BESTELL_ART_XD_ID                
          ,null               ---MARKT_BEST_LIEF_ART_XD_ID              
          ,null               ---MARKT_BESTELL_ART_LIEF_XD_ID           
          ,null               ---BESTELLUNG_XD_ID                       
                                                                        
        )                                                               
      """
    insertPredQuery
  } //end of getInsertSTASQuery

  /*
  * update query for the price and qty on ZB_LIEF_BESTELLUNG table based on the given  articles id  
  */
  var updateQuery = """ 
          update zb_lief_bestellung set bestell_menge = ? , ek_preis_eur = ? ,aend_pers_nr = ?, letz_aend_dat=?  where art_nr = ? and var = ? and gebi_nr = ? and tid = ? 
          """
  
  //To insert Remarks into ZB_UPLOAD_REMARKS table 
  var insertOrdArtRecQuery=""" 
   insert into ZB_UPLOAD_REMARKS                                  
        (                                                                                             
        BESTELL_NR                     ,                                                              
        ART_NR                         ,                                
        VAR                            ,                                
        GEBI_NR                        ,                                                                                             
        MENGE                          ,                                
        REMARKS                        ,                                
        ERST_PERS_NR                   ,                                
        ERST_DAT                       ,                                
        AEND_PERS_NR                   ,                                
        LETZ_AEND_DAT                                                                                              
        ) 
                values                                                          
        (
                ?,
                ?,
                ?,
                ?,
                ?,
                ?,
                ?,
                ?,
                ?,
                ?
                )
   """
  
  //To Update Remarks into ZB_UPLOAD_REMARKS table
   var updateQuerywithRemarks = """  update ZB_UPLOAD_REMARKS set MENGE = ? , REMARKS = ? ,ERST_PERS_NR = ?, ERST_DAT=?, AEND_PERS_NR=?,LETZ_AEND_DAT=?   where ART_NR = ? and VAR = ? and GEBI_NR = ? and BESTELL_NR = ? """
  
  /* Query to get the TID of ZB_BESTELLUNG table*/
  var newTIDQuery = "SELECT TID_SEQ.NEXTVAL as tid FROM dual"

  /* Query to get the NEW ORDER NUMBER . the -1 is done to avoid any duplication from the legacy sequence generation. refer to : generateUniqueOrderNumber() */
  var newOrdNrQuery = "  select HBJ_SEQ02.nextval + (c02k01.C02P02_GET_PAR_N('ZB','BEST_NR_ADD', 99000000 )-1) ordNr from dual"

  /*
   * This query used to check  for the existing orders with temp table.
   */
  var OrdNrTidQuery = """
          select bestell_nr  as ordNr
             ,tid         as tid
          from zb_bestellung 
          where  bestell_typ    ='STOC'
          and    bestell_status = 'NEW'
          and    lief_nr        = ?
          and    lager_lief_nr  = ?
          and    liefer_dat     = ?
          and    projekt_xd_id  = ?
    """

  var execIdUpdateQuery = """
     update   zb_bestellung 
     set markt_bestell_xd_id=?  
      where  bestell_typ    ='STOC'
       and    bestell_status <> 'EXP'
       and tid =?
       and  BESTELL_NR =?        
     """

  var updateSollmengeQuery = """
 update zb_bkz_verteilung  set soll_menge_1 =? ,AEND_PERS_NR =? where tid=? and art_nr=? and var=? and gebi_nr=?
     """

  /* Query to get the sales line id by giving the sales line number */
  var sqlToFetchProjVlXdId = """
      select a.PROJEKT_VL_XD_ID from zb_PROJEKTE_VL_XD a , zb_projekte_xd b
    where b.PROJEKT_XD_ID = ?
    and a.PROJEKT_XD_ID  = b.PROJEKT_XD_ID 
    and b.status != 'CLO' 
    """

  var isRecExistQuery: String = """
            select count(*) as cnt  from zb_lief_bestellung zlb
            where  zlb.tid        = ? 
            and    zlb.bestell_nr = ?
            and    zlb.art_nr     = ?
            and    zlb.var        = ?
            and    zlb.gebi_nr    = ?

        """
  
   var isRecExistQuerywithRemarks: String = """
            select count(*) as cnt  from ZB_UPLOAD_REMARKS zlb
            where  zlb.BESTELL_NR = ?
            and    zlb.ART_NR     = ?
            and    zlb.VAR        = ?
            and    zlb.GEBI_NR    = ?

        """
  
  var bbxdPriceUpdQry = """
               update zb_lief_bestellung lb set ek_preis_eur = ? , lb.aend_pers_nr = ?  ,lb.letz_aend_dat = sysdate where 
         
                     (lb.tid, lb.projektartikel_xd_id)  in (   select o.tid, zbv.projektartikel_xd_id     FROM zb_bestellung o,
                                    
                                          zb_bkz_verteilung zbv
                                          where zbv.projektartikel_xd_id = ?
                                          and zbv.tid = ?
                                          and zbv.tid_lief = o.tid 
                                          and o.bestell_typ ='BBSU'
                                          and o.bestell_dat = trunc(sysdate)
                                          and o.liefer_dat = trunc(?)
                                          and o.lager_lief_nr = ?
                                          and o.lief_nr = ?
                                          and o.bestell_status = 'NEW'
                                          and rownum = 1)
    """

  val getDsdOrdArticlesQry = """
      select 
               zb.bestell_nr          as ordNo                
                ,zb.bestell_status      as ordStatus
              ,zb.tid               as ord_tid
              ,zlb.art_nr             as artNo
              ,zlb.var                as varNo
              ,zlb.gebi_nr            as gebiNr             
                 
            from 
               zb_bestellung  zb
              ,zb_lief_bestellung zlb 
               
            where 1               = 1 
            AND   zb.tid          = zlb.tid
            AND zb.eksg_xd_id = ?
            AND zb.hier_lfd = ?
            AND zb.lief_nr = ?
            AND zb.BESTELL_TYP  = 'DSD'
            AND zb.BESTELL_DAT  = ?
            AND zb.liefer_dat = ?
            AND zb.bestell_status != 'EXP'
    """
  val qryForGettingArtPriceDetails = """
 select * from zb_avg_supplier_price
  """
  val qryForGettingUpdateArtCount = """
    select gueltig_ab fromDate ,gueltig_bis toDate from (
    select * from ma_var_lief_dat
    where 1=1
    and art_nr= ?
    and var= ?
    and lief_nr= ?
    and gueltig_ab > = ?
    order by gueltig_ab
)
where 1=1
and rownum < 2
    
    """
  
  val getStocOrdQuery = """ SELECT
                                             zb.tid            as tid             --- primary key
                                            ---article entity
                                            ,zlb.art_nr        as artNr           --article Nr 
                                            ,zlb.var           as varNr           --varient 
                                            ,zlb.gebi_nr       as gebiNr          --Bundle Nr 
                                            ,zlb.subsys_art_nr as subSysNr        --subsysdtem Nr
                                            ,zb.projekt_xd_id  as projektId       --assortment
                                            ,zb.bestell_dat    as ordDay          --Order Day
                                            
                                            ---Order  entity
                                            ,zb.bestell_nr     as OrdNr           --Order Nr
                                            ,zlb.bestell_menge as ordQty          --Order Quantity 
                                            ,zlb.ek_preis_eur  as ufmPrice        --ufm price     
                                            ,zb.bestell_status as ordStatus       --Order Status  
                                            ,nvl(zlb.artikel_status,'EXP') as artStatus
                                            ,trunc(zb.liefer_dat)     as delDay          --Delivery DAy
                                            ---DC entity
                                            ,zb.lager_lief_nr  as dcSuppNr        --DC/Lager Nr
                                            ---supplier entity
                                            ,zb.lief_nr          as suppNr         --supplier 
                                            
                                            ,zlb.liefer_menge    as grQty
                      ,zlb.we_box          as boxInfo        --GR box info from MDLS
                                            ,zlb.VERTEILTE_MENGE as distQty
                                            
                                           --, (nvl(zlb.LIEFER_MENGE,0) - nvl(zlb.VERTEILTE_MENGE, 0) )      as   remQty
                        ,decode (zlb.liefer_menge,null,(nvl(zlb.BESTELL_MENGE,0) - nvl(zlb.VERTEILTE_MENGE, 0)),(nvl(zlb.LIEFER_MENGE,0) - nvl(zlb.VERTEILTE_MENGE, 0) )  ) AS remQty       
                                            FROM 
                                                   zb_bestellung zb
                                                   ,zb_lief_bestellung zlb
                                                   ,li_lieferant ll
                                              WHERE 1                    = 1   
                                              AND   zb.tid               = zlb.tid
                                              ANd   zb.lief_nr           = ll.lief_nr
                                              AND   UPPER(zb.BESTELL_TYP)    = 'STOC'
                        AND   UPPER(zb.BESTELL_STATUS) = 'EXP'
                                             
                                              AND UPPER(ZLB.ARTIKEL_STATUS) = 'GRE'
                                              AND zlb.ART_NR = ?
                                              AND zlb.var = ?
                                              AND zlb.gebi_nr = ?
                                              AND zb.lager_lief_nr = ?
                                             

    """
/*
  * update query for the price and qty on ZB_LIEF_BESTELLUNG table based on the given  articles id  
  */
   var updateQueryforCorr = """ 
          update zb_lief_bestellung set liefer_menge = ?,  we_menge=?, we_box=?, aend_pers_nr = ?, letz_aend_dat=?  , artikel_status = ?,  PERS_NR_SPERR ='UI_BV' where art_nr = ? and var = ? and gebi_nr = ? and  bestell_nr = ? and tid = ?   
          """ 
    val artSuppMoqQuery = """
    select * from zb_avg_supplier_moq
    """
   
    val qryForUpdateSuppMoqDetails = """
    update zb_avg_supplier_moq set moq=?,letz_aend_dat=?,aend_pers_nr=?
                  where ART_NR = ? 
                  and VAR = ?
                  and GEBI_NR =?
                  and LIEF_NR = ?
   """
    val qry4InSupplierMoq = """
    insert into zb_avg_supplier_moq(             
                ART_NR                
               ,VAR                    
               ,GEBI_NR                
               ,LIEF_NR              
               ,MOQ                              
               ,ERST_PERS_NR   
               ,ERST_DAT               
               ,AEND_PERS_NR  
               ,LETZ_AEND_DAT 
               
               )
               
                 values  (
                ?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               ,?
               
               )
    """
    
   val querytogetBestellNr =""" select distinct bestell_nr from zb_bestellung where tid= ? """
   
   val querytogetTidLief=""" select tid_lief from zb_bkz_verteilung where tid =? and  art_nr = ? and var =? and gebi_nr =? """
   
   val qrygetBestellNr = """ SELECT DISTINCT bestell_nr
   FROM   zb_bestellung
   WHERE  tid IN (SELECT tid_lief
              FROM   zb_bestellung s,
                     zb_bkz_verteilung sa
              WHERE  s.bestell_typ = 'PRED'
                     AND s.tid = sa.tid
                      AND TRUNC(BESTELL_DAT)=TRUNC(SYSDATE)
                      AND sa.art_nr = ?
                     AND sa.var = ?
                     AND sa.gebi_nr = ?
                     AND s.hier_lfd = ?
                     and sa.akt_menge_1>0
                     )
    AND bestell_typ= 'STOC' """
   
}