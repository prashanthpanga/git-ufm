package net.metrosystems.ufm.orderimport.entity

import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.text.SimpleDateFormat
import java.util.Date
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.orderimport.OIErrors
import net.metrosystems.ufm.supplierassignment.entity.SAUtilGlue
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import net.metrosystems.ufm.suppliercommunication.handlers.SCOperationHandlerExport
import net.metrosystems.ufm.suppliercommunication.entity.SCGlue
import net.metrosystems.base.web.session.RootSession
import java.sql.CallableStatement
import java.sql.Types


@serializable
class OIReadGlue(filterEnty: Option[OIFilterEntity]) extends DBGlue[OIInfoEntity] {

  def defaultMapping = (rs: ResultSet) => new OIInfoEntity(rs.getInt("puar"), rs.getString("fileName"), DateUtil.dateTimewithSecsFormat.format(rs.getTimestamp("startDate")), if (rs.getTimestamp("endDate") != null) DateUtil.dateTimewithSecsFormat.format(rs.getTimestamp("endDate")) else "", rs.getString("status"), rs.getLong("execId"), rs.getString("createdBy"), if (rs.getInt("errCnt") > 0) true else false, getButtonStatus(rs.getLong("execId"), rs.getInt("puar")), if (rs.getInt("os_check") == 0) false else true)
  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head
  def save() = {}
  var osDeldate: Date = new Date

  /*load the files loaded information to show in the UI */

  def getFileLoadInfo(puar: Int, loadedDt: java.sql.Date): ListBuffer[OIInfoEntity] = {
    val con = RootApp.datasource.getConnection()
    var lbFileLoadInfo = new ListBuffer[OIInfoEntity]
    try {
      val qry = qry4FileLoadInfo
      log.debug("getFileLoadInfo qry :=>" + qry)
      var res = _load(qry, List(puar, loadedDt))

      res = res.map {
        ele =>
          {
            ele.startDate = if (ele.startDate != null && !ele.startDate.equals("")) DateUtil.getLocalDateTime(ele.startDate) else ele.startDate
            ele.endDate = if (ele.endDate != null && !ele.endDate.equals("")) DateUtil.getLocalDateTime(ele.endDate) else ele.endDate
            ele
          }
      }

      lbFileLoadInfo.++=:(res)
    } catch {
      case e: Exception => {
        log.error("getFileLoadInfo() operation is failed:", e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try    
    lbFileLoadInfo
  } // end of getFileLoadInfo

  /* get the error info for given execution id */
  def getErrInfo(selFile: OIInfoEntity, puar: Int, loadedDate: Date): ListBuffer[OIEntity] = {
    val con = RootApp.datasource.getConnection()
    var lbErrInfo = new ListBuffer[OIEntity]
    var prst: PreparedStatement = null
    var rs: java.sql.ResultSet = null

    try {
      prst = con.prepareStatement(qry4ErrInfo)
      prst.setLong(1, selFile.execId)
      rs = prst.executeQuery()
      while (rs.next()) {
        val oiEnty = OIEntity(puar, selFile.fileName, loadedDate, rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"), rs.getInt("SID"), 0,
          None, new Date(), "","", selFile.execId, "0", 0)
        oiEnty.processType_=(rs.getInt("processType"))
        if (rs.getString("DC") != null && rs.getInt("DC") != -1) oiEnty.dcNr_=(rs.getInt("DC"))

        val arryErrCode: Array[String] = if (rs.getString("errCode").length() > 0) rs.getString("errCode").split(',') else Array("")
        var lbErrCodes = new ListBuffer[String]
        for (a <- arryErrCode) {
          val errorCode = a.trim()
          lbErrCodes.append(errorCode)
          oiEnty.uniqueErrorDesc_=(OIErrors.OI_ERROR_DESC_PREFIX.trim().concat(errorCode))
          oiEnty.errorDescMap.put(errorCode, oiEnty.uniqueErrorDesc)
        }
        if (!lbErrCodes.isEmpty) lbErrCodes = lbErrCodes.sortWith(_ < _)
         if(!oiEnty.isPriceUpload && !oiEnty.isStockOrderCorr ){
          if(rs.getDate("deliveryDay")!=null){
           oiEnty.delDay_=(RootApp.dateFormat.parse(RootApp.dateFormat.format(rs.getDate("deliveryDay"))))}}
        oiEnty.suppNo_=(Option(rs.getInt("suplrNr")))
        oiEnty.liErrorCode.appendAll(lbErrCodes)
        lbErrInfo.append(oiEnty)
      }
    } catch {
      case e: Exception => {
        log.error("getErrInfo() operation is failed:", e)
        throw e
      }
    } finally {

      if (prst != null) prst.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of try    
    lbErrInfo
  } // end of getFileLoadInfo  

  def getChangedDateInfo(selFile: OIInfoEntity, puar: Int, loadedDate: Date): ListBuffer[OIEntity] = {

    val con = RootApp.datasource.getConnection()
    var lbErrInfo = new ListBuffer[OIEntity]
    var prst: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      prst = con.prepareStatement(qry4DateChangeInfo)
      prst.setLong(1, selFile.execId)
      rs = prst.executeQuery()
      while (rs.next()) {
        val oiEnty = OIEntity(puar, selFile.fileName, loadedDate, rs.getInt("ART_NR"), rs.getInt("VAR"), rs.getInt("GEBI_NR"), rs.getInt("SID"), rs.getInt("ORD_QTY"),
          None, new Date(),"", "", selFile.execId, "0", rs.getInt("HIER_LFD"))
        oiEnty.processType_=(rs.getInt("PROCESS_TYPE"))
        if (rs.getString("LAGER_LIEF_NR") != null && rs.getInt("LAGER_LIEF_NR") != -1) oiEnty.dcNr_=(rs.getInt("LAGER_LIEF_NR"))

        oiEnty.ProposedDate = if (rs.getDate("CALC_LIEFER_DAT") != null) RootApp.dateFormat.parse(RootApp.dateFormat.format(rs.getDate("CALC_LIEFER_DAT"))) else null
        oiEnty.osCalDate = if (rs.getDate("os_liefer_dat") != null) RootApp.dateFormat.parse(RootApp.dateFormat.format(rs.getDate("os_liefer_dat"))) else null
        //        oiEnty.dcDate = if (rs.getDate("lager_liefer_dat") != null) RootApp.dateFormat.parse(RootApp.dateFormat.format(rs.getDate("lager_liefer_dat"))) else null
        oiEnty.osChkVal = rs.getInt("OS_CHECK")
        oiEnty.dcCalDate = if (rs.getDate("DC_LIEFER_DAT") != null) RootApp.dateFormat.parse(RootApp.dateFormat.format(rs.getDate("DC_LIEFER_DAT"))) else null
        oiEnty.status_=(rs.getString("STATUS"))
        oiEnty.delDay_=(RootApp.dateFormat.parse(RootApp.dateFormat.format(rs.getDate("LIEFER_DAT"))))
        oiEnty.suppNo_=(Option(rs.getInt("LIEF_NR")))
        oiEnty.projID = rs.getLong("PROJEKT_XD_ID")
        oiEnty.subSysNr = rs.getInt("SUBSYS_ART_NR")
        oiEnty.projektartikelId = rs.getInt("PROJEKTARTIKEL_XD_ID")
        oiEnty.ordPrice = rs.getFloat("EK_PREIS_EUR")

        lbErrInfo.append(oiEnty)
      }
    } catch {
      case e: Exception => {
        log.error("getErrInfo() operation is failed:", e)
        throw e
      }
    } finally {

      if (prst != null) prst.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of try    
    lbErrInfo
  }

  def getChangedDateInfoStock(selFile: OIInfoEntity, puar: Int, loadedDate: Date): ListBuffer[OIEntity] = {

    val con = RootApp.datasource.getConnection()
    var lbStocErrInfo = new ListBuffer[OIEntity]
    var prst: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      prst = con.prepareStatement(qry4DateChangeInfoStock)
      prst.setLong(1, selFile.execId)
      rs = prst.executeQuery()
      while (rs.next()) {
        val oiEnty = OIEntity(puar, selFile.fileName, loadedDate, rs.getInt("ART_NR"), rs.getInt("VAR"), rs.getInt("GEBI_NR"), 0, rs.getInt("ORD_QTY"),
          None, new Date(), "","", selFile.execId, "0", rs.getInt("HIER_LFD"))
        oiEnty.processType_=(rs.getInt("PROCESS_TYPE"))
        if (rs.getString("LAGER_LIEF_NR") != null && rs.getInt("LAGER_LIEF_NR") != -1) oiEnty.dcNr_=(rs.getInt("LAGER_LIEF_NR"))

        oiEnty.ProposedDate = if (rs.getDate("CALC_LIEFER_DAT") != null) RootApp.dateFormat.parse(RootApp.dateFormat.format(rs.getDate("CALC_LIEFER_DAT"))) else null
        oiEnty.osCalDate = if (rs.getDate("os_liefer_dat") != null) RootApp.dateFormat.parse(RootApp.dateFormat.format(rs.getDate("os_liefer_dat"))) else null
        oiEnty.osChkVal = rs.getInt("OS_CHECK")
        oiEnty.dcCalDate = if (rs.getDate("DC_LIEFER_DAT") != null) RootApp.dateFormat.parse(RootApp.dateFormat.format(rs.getDate("DC_LIEFER_DAT"))) else null
        oiEnty.status_=(rs.getString("STATUS"))
        oiEnty.delDay_=(RootApp.dateFormat.parse(RootApp.dateFormat.format(rs.getDate("LIEFER_DAT"))))
        oiEnty.suppNo_=(Option(rs.getInt("LIEF_NR")))
        oiEnty.projID = rs.getLong("PROJEKT_XD_ID")
        oiEnty.subSysNr = rs.getInt("SUBSYS_ART_NR")
        oiEnty.projektartikelId = rs.getInt("PROJEKTARTIKEL_XD_ID")
        oiEnty.ordPrice = rs.getFloat("EK_PREIS_EUR")
        oiEnty.dcHolidayDate = if (rs.getDate("DC_LIEFER_DAT") != null) RootApp.dateFormat.parse(RootApp.dateFormat.format(rs.getDate("DC_LIEFER_DAT"))) else null

        lbStocErrInfo.append(oiEnty)
      } //end of try
    } catch {
      case e: Exception => {
        log.error("getErrInfo() operation is failed:", e)
        throw e
      }
    } finally {

      if (prst != null) prst.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    lbStocErrInfo
  }

  /**
   * get execution from zb_import_info_seq sequence
   */
  def getExecId(): Long = {
    val con = RootApp.datasource.getConnection()
    var rs: ResultSet = null
    var execId = int2long(0)
    try {
      rs = con.prepareStatement("select ZUI_SEQ01.nextval from dual").executeQuery()
      execId = if (rs.next()) (rs.getLong(1) != 0) match { case true => rs.getLong(1); case false => int2long(1) } else int2long(1)
    } catch {
      case e: Exception => {
        log.error("", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    execId
  } // end of getExecId

  /**
   * get orderList for given execId
   */

  def getEntities(excId: Long, puar: Int): ListBuffer[OIGenericEntity] = {
    var con: Connection = null
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    var lbEntities = new ListBuffer[OIGenericEntity]()
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(orderListQuery)
      pstmt.setInt(1, excId.toInt)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        val oiGenEnty = OIGenericEntity(
          puar,
          excId,
          rs.getLong("ordNo"),
          rs.getDate("ordDay"),
          rs.getDate("delDay"),
          rs.getInt("suppNo"),
          rs.getString("ord_Typ"),
          rs.getString("ord_status"),
          rs.getInt("sid"))
        oiGenEnty.projId = rs.getLong("projId")
        oiGenEnty.dcDeldate = rs.getDate("dcdeldate")
        lbEntities.append(oiGenEnty)
      }
    } catch {
      case e: Exception => {
        log.error("error while executing getEntities in FileUpload", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    lbEntities
  }

  def getStockDistEntities(excId: Long, puar: Int): ListBuffer[(Long, Long, Long, Date, Int, Int, Int, Int, Int, Int, String, String, String)] = {
    var con: Connection = null
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    var lbEntities = new ListBuffer[(Long, Long, Long, Date, Int, Int, Int, Int, Int, Int, String, String, String)]()
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(orderList4StocDisQuery)
      pstmt.setLong(1, excId)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        val oiGenEnty = (
          rs.getLong("tid"),
          rs.getLong("tid_lief"),
          excId,
          rs.getDate("delDay"),
          puar,
          rs.getInt("dcNo"),
          rs.getInt("art_nr"),
          rs.getInt("var"),
          rs.getInt("gebi_nr"),
          rs.getInt("ProjArtXdID"),
          rs.getString("bestell_typ"),
          rs.getString("status_export_store"),
          rs.getString("status_export_mdls"))
        lbEntities.append(oiGenEnty)
      }
    } catch {
      case e: Exception => {
        log.error("error while executing getStockDistEntities in FileUpload", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    lbEntities
  }

  /*To get ButtonSatus*/
  def getButtonStatus(excId: Long, puar: Int): Boolean = {
    var con: Connection = null
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    var isEnable: Boolean = false
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(orderListQuery)
      pstmt.setInt(1, excId.toInt)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        isEnable = true
      }
      isEnable = isEnable || getButtonStatus4StockDis(excId, con)
    } catch {
      case e: Exception => {
        log.error("failed to  getButtonStatus", e)
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    isEnable
  }

  /*To get ButtonSatus*/
  def getButtonStatus4StockDis(excId: Long, con: Connection): Boolean = {
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    var isEnable: Boolean = false
    try {
      pstmt = con.prepareStatement(orderList4StocDisQuery)
      pstmt.setLong(1, excId)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        isEnable = true
      }
    } catch {
      case e: Exception => {
        log.error("failed to getButtonStatus4StockDis ", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    }
    isEnable
  }

  /**
   * To get supplier entities from In memory
   */
  def getSupplierList(mdArtList: List[ArticleInfoEntity], suppNo: Int, stHierLfd: Int) = {

    val con = RootApp.datasource.getConnection()
    var supList = ListBuffer[Int]()
    log.info("listttt"+mdArtList)
    con.setAutoCommit(false)
    var prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    var prstTempIns: PreparedStatement = null
    var prst: PreparedStatement = null

    try {
      /** Inserting filtered articles into temp table and joining with the article supplier master data tables */
      mdArtList.foreach(art => {
        prstIns.setInt(1, art.artno)
        prstIns.setInt(2, art.varno)
        prstIns.setInt(3, art.gbno)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /** Insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.*/
      val tempInsQry = getTempArtVarGebiSuppQuery() + getTempAVGSuppQryWhereClause(suppNo)
      prstTempIns = con.prepareStatement(tempInsQry)
      log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)

      log.debug("Start  tempArtVarGebiSuppQuery...Call=>" + System.currentTimeMillis())
      prstTempIns.execute()
      log.debug("End  tempArtVarGebiSuppQuery...  Call=>" + System.currentTimeMillis())

      /** Prepare the artikel and supplier query by taking the selected input */
      val artSuppQuery = getArtSuppActQryHead() + getArtSuppQryHeadWhereClause(suppNo)

      log.debug("Query for Article  Supplier from master tables Info:" + artSuppQuery)
      val prst = con.prepareStatement(artSuppQuery.toString())

      log.debug("Start  artSuppQuery ...Call=>" + System.currentTimeMillis())
      prst.setInt(1, stHierLfd)
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {
        //Supplier list entities  
        supList += rs.getInt("suppNr")
      } //end of while
      if (rs != null) rs.close()
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:", sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("getArtSuppList for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (con != null) con.close()
    } //end of try
    supList.toList.distinct
  }
   /**
   * To get supplier entities from In memory
   */
  def getSupplierListForSupplierMOQ(mdArtList: List[ArticleInfoEntity], suppNo: Int) = {

    val con = RootApp.datasource.getConnection()
    var supList = ListBuffer[Int]()
    log.info("listttt"+mdArtList)
    con.setAutoCommit(false)
    var prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    var prstTempIns: PreparedStatement = null
    var prst: PreparedStatement = null

    try {
      /** Inserting filtered articles into temp table and joining with the article supplier master data tables */
      mdArtList.foreach(art => {
        prstIns.setInt(1, art.artno)
        prstIns.setInt(2, art.varno)
        prstIns.setInt(3, art.gbno)
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /** Insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.*/
      val tempInsQry = getTempArtVarGebiSuppQuery() + getTempAVGSuppQryWhereClause(suppNo)
      prstTempIns = con.prepareStatement(tempInsQry)
      log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)

      log.debug("Start  tempArtVarGebiSuppQuery...Call=>" + System.currentTimeMillis())
      prstTempIns.execute()
      log.debug("End  tempArtVarGebiSuppQuery...  Call=>" + System.currentTimeMillis())

      /** Prepare the artikel and supplier query by taking the selected input */
      val artSuppQuery = getArtSuppActQryHead() + getArtSuppQryHeadWhereClause(suppNo)

      log.debug("Query for Article  Supplier from master tables Info:" + artSuppQuery)
      val prst = con.prepareStatement(artSuppQuery.toString())

      log.debug("Start  artSuppQuery ...Call=>" + System.currentTimeMillis())
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {
        //Supplier list entities  
        supList += rs.getInt("suppNr")
      } //end of while
      if (rs != null) rs.close()
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:", sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("getArtSuppList for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (con != null) con.close()
    } //end of try
    supList.toList.distinct
  }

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

  /**
   * To add the supplier entities to the filtered
   * artikel entities [ArtVarGeb  StkOrdSupplierEntity]
   */
  def getSupplierListforDsd(oiList: OIEntity): Boolean = {
    val suppList = HashMap[ArtVarGeb, ListBuffer[(Int, String)]]()
    var isSupplierValid = true
    var prst: PreparedStatement = null
    var prstTempIns: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    con.setAutoCommit(false)
    var prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    try {
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      prstIns.setInt(1, oiList.art)
      prstIns.setInt(2, oiList.variant)
      prstIns.setInt(3, oiList.gebi)
      prstIns.addBatch()

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())
      val tempInsQry = getArtSuppActQryHeadDsd()
      log.debug("Query for Article  Supplier from master tables Info:" + getArtSuppActQryHeadDsd)
      prst = con.prepareStatement(tempInsQry)

      println(DateUtil.toSqlDate(oiList.delDay))
      prst.setDate(1, DateUtil.toSqlDate(oiList.delDay))
      prst.setInt(2, oiList.suppNo.get)
      prst.setInt(3, oiList.hier_lfd)

      log.debug("Start  artSuppQuery ...Call=>" + System.currentTimeMillis())
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {
        var avg = ArtVarGeb(rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"))
        var suppNr = rs.getInt("suppNr")
        var suppName = rs.getString("suppName")
        suppList.contains(avg) match {
          case true  => suppList.get(avg).get.+=((suppNr, suppName))
          case false => suppList.+=(avg -> ListBuffer((suppNr, suppName)))

        }
      }
      /*oiList.foreach(oiEnty => {
        // check the sperr status of the DC
        
        
        // Check the given supplier is valid or not
        (oiEnty.suppNo != None) match {
          case true => suppList.contains(oiEnty.avg) match {
            case true  =>if(!suppList.get(oiEnty.avg).get.map(_._1).contains(oiEnty.suppNo.get)) oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
            case false => oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
          }
          
          case false => suppList.contains(oiEnty.avg) match {
            case true  => {val supp = suppList.get(oiEnty.avg).get.sortBy(_._2).head;oiEnty.suppNo=Some((supp._1))}
            case false => oiEnty.liErrorCode.append(OIErrors.NO_SUPPLIER_FOUND_104)
          }
        }

      })*/
      isSupplierValid = suppList.contains(oiList.avg)
      if (con != null) con.commit
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:", sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("getArtSuppList for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (con != null) con.close
    } //end of try
    isSupplierValid
  } //end of addArtSuppList
  /*Get the distributin tid for the given store in the file */
  def isDistExists(lbOIEnty: ListBuffer[OIEntity]) = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {

      log.debug(" qry4GetDistTid => " + qry4GetDistTid)
      pstmt = con.prepareStatement(qry4GetDistTid)

      lbOIEnty.filter(_.liErrorCode.isEmpty).foreach(oiEnty => {
        //pstmt.setInt(1, 1) //erste_zweite_lief_kz
        pstmt.setInt(1, oiEnty.hier_lfd)
        pstmt.setInt(2, oiEnty.dcNr)
        pstmt.setLong(3, oiEnty.projID) // project id 
        pstmt.setDate(4, DateUtil.toSqlDate(oiEnty.delDay))
        pstmt.setInt(5, oiEnty.projektartikelId)
        rs = pstmt.executeQuery()
        while (rs.next()) {
          oiEnty.distTid_=(rs.getLong("distTid"))
          oiEnty.storeGroupID_=(rs.getString("storeGroupID"))

          oiEnty.dcMoq_=(rs.getFloat("moq"))
          oiEnty.dcOrdFactor_=(if (rs.getInt("isMultiple") == 0) false else true)
          oiEnty.cutOffTime_=(rs.getInt("cutoffTime"))
        }
        oiEnty.distTid <= 0 match {
          case true => oiEnty.liErrorCode.append(OIErrors.INV_NIGHTRUN_ST_008);
          case _    => /*do nothing */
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
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
  } // end of  setInfo  

  /*Get all the Exported project information to avoid processing of file upload for exported projects */
  def getAllExportedProjInfo() = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val expProjList = ListBuffer[ExportedProjEntity]()
    try {

      log.debug(" qry4ExportedProjects => " + qry4ExportedProjects)
      pstmt = con.prepareStatement(qry4ExportedProjects)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        expProjList.+=(ExportedProjEntity(rs.getLong("proId"), rs.getDate("orderDay"), rs.getDate("deliveryDay"), rs.getInt("dcNr"), rs.getInt("cutoffTime")))
      }
      expProjList
    } catch {
      case sqlE: SQLException => {
        log.error("OIReadGlue() =>   getAllExportedProjInfo() SQL operation is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OIReadGlue() =>  getAllExportedProjInfo() operation is failed:", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
  } // end of  getAllExportedProjInfo  

  /*Get the distributin tid for the given store in the file */
  def setMOQandFactor(lbOIEnty: ListBuffer[OIEntity]) = {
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
            val supMOQndFactor = getSuppMOQAndFactor(oiEnty.avg, oiEnty.suppNo.get)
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
  
  /**To get the moq and  factor   for that DC and article */
  def getSuppMOQAndFactor(avg: ArtVarGeb, suppNo: Int): (Float, Boolean) = {
    val con = RootApp.datasource.getConnection()
    val pstmtt = con.prepareStatement(artSupMOQQuery)
    val pStmt = con.prepareStatement(artSuppMOQFactorQuery())
    var rs: java.sql.ResultSet = null
    var resultSet:java.sql.ResultSet = null
    var result: (Float, Boolean) = (1f, false)
    try {
      /* set the input values */
      pStmt.setInt(1, avg.artNo)
      pStmt.setInt(2, avg.varNo)
      pStmt.setInt(3, avg.gebNo)
      pStmt.setInt(4, suppNo)
      pstmtt.setInt(1, avg.artNo)
      pstmtt.setInt(2, avg.varNo)
      pstmtt.setInt(3, avg.gebNo)
      pstmtt.setInt(4, suppNo)
      resultSet = pstmtt.executeQuery()
      rs = pStmt.executeQuery()
      var moq = 1f; var suppFactor = false;
      if(resultSet.next()){
                moq = resultSet.getFloat("moq")
                if(rs.next()){ 
                  suppFactor  = if(rs.getInt("isMultiple") == 0) false else true}
              }
       else if(rs.next()) {
        moq = rs.getFloat("moq")
        suppFactor = if (rs.getInt("isMultiple") == 0) false else true
      } //end of while  
      result = (moq, suppFactor)

    } catch {
      case sqlE: SQLException => {
        log.error(" SAUtilGlue() =>getSuppMOQAndFactor()  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error(" SAUtilGlue() => getSuppMOQAndFactor()  failed:" ,e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (con != null) con.close()
    } //end of finally
    result
  } //end of getSuppMOQAndFactor

  /**
   * To add the supplier entities to the filtered
   * artikel entities [ArtVarGeb  StkOrdSupplierEntity]
   */
  def checkArtDCSuppRelation4Stock(oiList: ListBuffer[OIEntity]) = {
    val suppList = HashMap[ArtVarGeb, ListBuffer[(Int, String)]]()
    var prst: PreparedStatement = null
    var prstTempIns: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    var prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    con.setAutoCommit(false)
    try {
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      oiList.groupBy(_.avg).foreach(liEle => {
        prstIns.setInt(1, liEle._2.head.art)
        prstIns.setInt(2, liEle._2.head.variant)
        prstIns.setInt(3, liEle._2.head.gebi)
        prstIns.addBatch()

      })

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /*
		    * insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.
		    */
      val tempInsQry = getTempArtVarGebiSuppQuery()
      prstTempIns = con.prepareStatement(tempInsQry)
      log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)

      log.debug("Start  tempArtVarGebiSuppQuery...Call=>" + System.currentTimeMillis())
      prstTempIns.execute()
      log.debug("End  tempArtVarGebiSuppQuery...  Call=>" + System.currentTimeMillis())

      /* Prepare the artikel and supplier query by taking the selected input */
      val artSuppQuery = getArtSuppQryHead

      log.debug("Query for Article  Supplier from master tables Info:" + getArtSuppQryHead)
      val prst = con.prepareStatement(artSuppQuery.toString())

      log.debug("Start  artSuppQuery ...Call=>" + System.currentTimeMillis())
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {
        // Supplier Entity
        var avg = ArtVarGeb(rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"))
        var suppNr = rs.getInt("suppNr")
        var suppName = rs.getString("suppName")
        suppList.contains(avg) match {
          case true  => suppList.get(avg).get.+=((suppNr, suppName))
          case false => suppList.+=(avg -> ListBuffer((suppNr, suppName)))

        }
      }
      oiList.foreach(oiEnty => {
        // check the sperr status of the DC
        getArtDcSperrStatus(oiEnty, con)

        // Check the given supplier is valid or not
        (oiEnty.suppNo != None) match {
          case true => suppList.contains(oiEnty.avg) match {
            case true  => if (!suppList.get(oiEnty.avg).get.map(_._1).contains(oiEnty.suppNo.get)) oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
            case false => oiEnty.liErrorCode.append(OIErrors.INV_SUPP_005)
          }

          case false => suppList.contains(oiEnty.avg) match {
            case true  => { val supp = suppList.get(oiEnty.avg).get.sortBy(_._2).head; oiEnty.suppNo = Some((supp._1)) }
            case false => oiEnty.liErrorCode.append(OIErrors.NO_SUPPLIER_FOUND_104)
          }
        }

      })
      if (con != null) con.commit
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:", sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("getArtSuppList for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (con != null) con.close
    } //end of try
  } //end of addArtSuppList

  /**
   * To add the supplier entities to the filtered
   * artikel entities [ArtVarGeb  StkOrdSupplierEntity]
   */
  def checkArtSuppRelation4OMXD(oiList: OIEntity): Boolean = {
    val suppList = HashMap[ArtVarGeb, ListBuffer[(Int, String)]]()
    var prst: PreparedStatement = null
    var prstTempIns: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    var prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
    con.setAutoCommit(false)
    var isSupplierValid = false
    try {
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */

      prstIns.setInt(1, oiList.art)
      prstIns.setInt(2, oiList.variant)
      prstIns.setInt(3, oiList.gebi)
      prstIns.addBatch()

      log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>" + System.currentTimeMillis())

      /*
        * insert supplier info  data into temp table "zb_temp_artvargebi_supp" from ma_hier_var_gebi_lief_dat table for the filtered articles.
        */

      val tempInsQry = getTempArtVarGebiSuppQuery4OMBBXD() + getTempAVGSuppQryWhereClause(oiList.suppNo.get)
      prstTempIns = con.prepareStatement(tempInsQry)
      log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)

      log.debug("Start  tempArtVarGebiSuppQuery...Call=>" + System.currentTimeMillis())
      prstTempIns.execute()
      log.debug("End  tempArtVarGebiSuppQuery...  Call=>" + System.currentTimeMillis())

      /* Prepare the artikel and supplier query by taking the selected input */
      val artSuppQuery = getArtSuppActQryHead4OMBBXD() + getArtSuppSerchQry4OMBBXD(oiList.isPriceUpload,oiList.delDay, oiList.suppNo.get)

      log.debug("Query for Article  Supplier from master tables Info:" + artSuppQuery)
      val prst = con.prepareStatement(artSuppQuery.toString())

      log.debug("Start  artSuppQuery ...Call=>" + System.currentTimeMillis())
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {
        // Supplier Entity
        var avg = ArtVarGeb(rs.getInt("artNr"), rs.getInt("varNr"), rs.getInt("gebiNr"))
        var suppNr = rs.getInt("suppNr")
        var suppName = rs.getString("suppName")
        suppList.contains(avg) match {
          case true  => suppList.get(avg).get.+=((suppNr, suppName))
          case false => suppList.+=(avg -> ListBuffer((suppNr, suppName)))

        }
      }

      /*// Check the given supplier is valid or not
        (oiList.suppNo != None) match {
          case true => suppList.contains(oiList.avg) match {
            case true  =>if(!suppList.get(oiList.avg).get.map(_._1).contains(oiList.suppNo.get)) oiList.liErrorCode.append(OIErrors.SUPP_NOT_EXIST_FOR_OM_BBXD_RUSH_DEFAULT_015)
            case false => oiList.liErrorCode.append(OIErrors.SUPP_NOT_EXIST_FOR_OM_BBXD_RUSH_DEFAULT_015)
          }
          
          case false => suppList.contains(oiList.avg) match {
            case true  => {val supp = suppList.get(oiList.avg).get.sortBy(_._2).head;oiList.suppNo=Some((supp._1))}
            case false => oiList.liErrorCode.append(OIErrors.SUPP_NOT_EXIST_FOR_OM_BBXD_RUSH_DEFAULT_015)
          }
        }
*/
      isSupplierValid = suppList.contains(oiList.avg)

      if (con != null) con.commit
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getArtSuppList for a given filter criteria is failed:", sqlE)
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("getArtSuppList for a given filter criteria is failed:", e)
        throw e
      }
    } finally {
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (con != null) con.close
    } //end of try
    isSupplierValid
  } //end of addArtSuppList

  /* To get the SperrStatus (  blocking code )of the article and dc combination  i.e. if dc sperr status is true then disable the component  */
  def getArtDcSperrStatus(oiEnty: OIEntity, con: Connection) = {
    var rs: java.sql.ResultSet = null
    var pStmt: PreparedStatement = null
    val grLevelId = 0
    var blnSLRecFound: Boolean = false
    try {
      pStmt = con.prepareStatement(this.query4ArtDCSperrStatus.toString())
      pStmt.setInt(1, oiEnty.art)
      pStmt.setInt(2, oiEnty.dcNr)
      pStmt.setInt(3, RootApp.vl_HierLfd)
      pStmt.setDate(4, DateUtil.toSqlDate(oiEnty.delDay))

      rs = pStmt.executeQuery()
      while (rs.next()) blnSLRecFound = true
      /*This is special check that if the delivery day is today and record is not found  then check for the next day validity to order the article
       * because in MMS article may be  valid from next day  
       *   */
      (DateUtil.isCurrentDate(oiEnty.delDay) && !blnSLRecFound) match {
        case true => {
          pStmt.setDate(4, DateUtil.toSqlDate(DateUtil.getNextDayDate(oiEnty.delDay)))
          rs = pStmt.executeQuery()
          while (rs.next()) blnSLRecFound = true
        }
        case _ => /*nothing to do */
      } // end of match 

      if (!blnSLRecFound) oiEnty.liErrorCode.append(OIErrors.INV_ART_DC_013)

    } catch {
      case e: Exception => log.error(" getArtDcSperrStatus() ", e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close
    }
    blnSLRecFound
  } //end of getArtDcSperrStatus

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

  // UFM-322: As a buyer i need to have in OM BBxD rush new process the possibility to validate the planned delivery day against the order scheme to avoid costs for additional/exceptional deliveries   
  def getOsDelday(oiEntity: OIEntity): Date = {
    var stmt: CallableStatement = null
    var con: Connection = null
    var IndelDate: Date = if (oiEntity.ProposedDate != null) oiEntity.ProposedDate else oiEntity.delDay
    if (oiEntity.suppNo != null && !oiEntity.suppNo.toString().trim().equals("")) {
      try {
        con = RootApp.datasource.getConnection()
        stmt = con.prepareCall("{? = call zb020k01.GET_RUSH_LIEFDAT(?,?,?,?)}")

        //set out parameters
        stmt.registerOutParameter(1, java.sql.Types.DATE)

        //set Input parameters
        stmt.setDate(2, DateUtil.toSqlDate(IndelDate))
        stmt.setInt(3, oiEntity.suppNo.get)
        if (oiEntity.projID != 0)
          stmt.setLong(4, oiEntity.projID)
        else stmt.setString(4, null)
        if ((oiEntity.dcNr != 0) && (oiEntity.dcNr != -1))
          stmt.setInt(5, oiEntity.dcNr)
        else stmt.setString(5, null)

        // Execute the Function call 
        stmt.execute()

        osDeldate = stmt.getDate(1)
        println(osDeldate)
      } catch {
        case sqlE: SQLException => {
          throw sqlE
        }
        case e: Exception => {
          throw e
        }
      } finally {
        if (stmt != null) stmt.close()
        if (con != null) con.close()
      } //end of finally
    }
    osDeldate
  } //end of getOsDelday

  def calLeadtimeCorrDelDateForDC(delDay: Date, dcNr: Int): Date = {
    var stmt: CallableStatement = null
    val con = RootApp.datasource.getConnection()
    var ordDay = new Date

    /** Get the In Memory Article Information */
    try {
      log.debug("Start calLeadtimeCorrDelDateForDC ...")

      stmt = con.prepareCall("{? = call zb020k01.GET_DC_DEL_DATE(?,?,?)}")
      log.debug(" calLeadtimeCorrDelDateForDC: function  call zb020k01.GET_DC_DEL_DATE(?,?,?) ")
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.DATE)
      //set Input parameters
      stmt.setInt(2, dcNr)
      stmt.setDate(3, DateUtil.toSqlDate(ordDay))
      stmt.setDate(4, DateUtil.toSqlDate(delDay))
      // Execute the procedure call 
      stmt.execute()
      val dcCalDate = stmt.getDate(1)
      log.debug(dcCalDate+"---- dc Calculated Date")
      dcCalDate
    } catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally
  } //end of calLeadtimeCorrDelDateForDC

  /**
   * To validate given dc del date
   */

  def checkvalidDelDateForDC(dcNum: Int, ordDate: Date, delDay: Date): (String, String) = {
    var stmt: CallableStatement = null
    val con = RootApp.datasource.getConnection()
    /** Get the In Memory Article Information */
    try {
      stmt = con.prepareCall("{call zb020k01.VALIDATE_DC_DEL_DATE(?,?,?,?)}")
      log.debug(" checkvalidDelDateForDC: procedure   Before call zb020k01.VALIDATE_DC_DEL_DATE(?,?,?,?) "+"dc-No:"+dcNum+"ordDate:"+ordDate+"delDay :"+delDay)
      //set Input parameters
      stmt.setInt(1, dcNum)
      stmt.setDate(2, DateUtil.toSqlDate(ordDate))
      stmt.setDate(3, DateUtil.toSqlDate(delDay))
      //set out parameters
      stmt.registerOutParameter(4, java.sql.Types.DATE)
      // Execute the procedure call 
      stmt.execute()    
      val df = new SimpleDateFormat("dd.MM.yyyy")
      log.debug(" checkvalidDelDateForDC: procedure  After call zb020k01.VALIDATE_DC_DEL_DATE(?,?,?,?) "+"dc-No:"+dcNum+"ordDate:"+ordDate+"delDay :"+delDay+"Result Date:"+stmt.getDate(4))
      def nextValidDate = synchronized{df.parse(df.format(stmt.getDate(4)))}
      val validOrNot = if (DateUtil.isSameDay(delDay, nextValidDate)) "true" else "false"
      (validOrNot, df.format(nextValidDate))
    } catch {    
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally
  } //end of checkvalidDelDateForDC

  /*Update modified DC Deldates */
  def updCalDcDeldate(execId: Long, lbOIEnty: ListBuffer[OIEntity], prevDate: Date) = {
    val con = RootApp.datasource.getConnection()
    var prstIns = con.prepareStatement(qry4DcDeldayUpdate)
    log.debug(" qry4DcDeldayUpdate=> " + qry4DcDeldayUpdate)

    try {
      /** Updating the Delivery Dates  */
      lbOIEnty.foreach(art => {
        (art.dcCalDate != null) match {
          case true  => prstIns.setDate(1, DateUtil.toSqlDate(art.dcCalDate))
          case false => prstIns.setNull(1, Types.DATE)
        }

        (art.osCalDate != null) match {
          case true  => prstIns.setDate(2, DateUtil.toSqlDate(art.osCalDate))
          case false => prstIns.setNull(2, Types.DATE)
        }
        (art.ProposedDate != null) match {
          case true  => prstIns.setDate(3, DateUtil.toSqlDate(art.ProposedDate))
          case false => prstIns.setNull(3, Types.DATE)
        }

        prstIns.setLong(4, execId) // execution id
        prstIns.setLong(5, art.projID)
        prstIns.setInt(6, art.suppNo.get)
        prstIns.setInt(7, art.dcNr)
        prstIns.setDate(8, DateUtil.toSqlDate(prevDate))
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for qry4DcDeldayUpdate...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch()
      log.debug("End  executeBatch for  qry4DcDeldayUpdate ...Call=>" + System.currentTimeMillis())

    } catch {
      case sqlE: SQLException => {
        log.error("OIReadGlue() =>   insCalDcDeldate() SQL operation is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OIReadGlue() =>  insCalDcDeldate() operation is failed:", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (prstIns != null) prstIns.close()
      if (con != null) con.close()
    } //end of try
  } // end of  updCalDcDeldate 
  
  def updSDCalDcDeldate(execId: Long, lbOIEnty: ListBuffer[OIEntity], prevDate: Date) = {
    val con = RootApp.datasource.getConnection()
    var prstIns = con.prepareStatement(qry4SDDcDeldayUpdate)
    log.debug(" qry4DcDeldayUpdate=> " + qry4SDDcDeldayUpdate)

    try {
      /** Updating the Delivery Dates  */
      lbOIEnty.foreach(art => {
        (art.dcCalDate != null) match {
          case true  => prstIns.setDate(1, DateUtil.toSqlDate(art.dcCalDate))
          case false => prstIns.setNull(1, Types.DATE)
        }

        (art.osCalDate != null) match {
          case true  => prstIns.setDate(2, DateUtil.toSqlDate(art.osCalDate))
          case false => prstIns.setNull(2, Types.DATE)
        }
        (art.ProposedDate != null) match {
          case true  => prstIns.setDate(3, DateUtil.toSqlDate(art.ProposedDate))
          case false => prstIns.setNull(3, Types.DATE)
        }

        prstIns.setLong(4, execId) // execution id
        prstIns.setLong(5, art.projID)
        prstIns.setInt(6, art.dcNr)
        prstIns.setDate(7, DateUtil.toSqlDate(prevDate))
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for qry4DcDeldayUpdate...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch()
      log.debug("End  executeBatch for  qry4DcDeldayUpdate ...Call=>" + System.currentTimeMillis())

    } catch {
      case sqlE: SQLException => {
        log.error("OIReadGlue() =>   insCalDcDeldate() SQL operation is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OIReadGlue() =>  insCalDcDeldate() operation is failed:", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (prstIns != null) prstIns.close()
      if (con != null) con.close()
    } //end of try
  } // end of  updSDCalDcDeldate 

  def updDeldate(execId: Long, lbOIEnty: ListBuffer[OIEntity], prevDate: Date) = {
    val con = RootApp.datasource.getConnection()
    var prstIns = con.prepareStatement(qry4DeldayUpdate)
    log.debug(" qry4DeldayUpdate=> " + qry4DeldayUpdate)

    try {
      /** Updating the Delivery Dates  */
      lbOIEnty.foreach(art => {
        (art.delDay != null) match {
          case true  => prstIns.setDate(1, DateUtil.toSqlDate(art.delDay))
          case false => prstIns.setNull(1, Types.DATE)
        }

        prstIns.setLong(2, execId) // execution id
        prstIns.setLong(3, art.projID)
        prstIns.setInt(4, art.suppNo.get)
        prstIns.setInt(5, art.dcNr)
        prstIns.setDate(6, DateUtil.toSqlDate(prevDate))
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for qry4DeldayUpdate...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch()
      log.debug("End  executeBatch for  qry4DeldayUpdate ...Call=>" + System.currentTimeMillis())

    } catch {
      case sqlE: SQLException => {
        log.error("OIReadGlue() =>   updDeldate() SQL operation is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OIReadGlue() =>  updDeldate() operation is failed:", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (prstIns != null) prstIns.close()
      if (con != null) con.close()
    } //end of try
  } // end of  updDeldate 
  
    def updDsdDeldate(execId: Long, lbOIEnty: ListBuffer[OIEntity], prevDate: Date) = {
    val con = RootApp.datasource.getConnection()
    var prstIns = con.prepareStatement(qry4DsdDeldayUpdate)
    log.debug(" qry4DeldayUpdate=> " + qry4DsdDeldayUpdate)

    try {
      /** Updating the Delivery Dates  */
      lbOIEnty.foreach(art => {
        (art.delDay != null) match {
          case true  => prstIns.setDate(1, DateUtil.toSqlDate(art.delDay))
          case false => prstIns.setNull(1, Types.DATE)
        }
        prstIns.setLong(2, execId) // execution id
        prstIns.setLong(3, art.projID)
        prstIns.setInt(4, art.suppNo.get)
        prstIns.setDate(5, DateUtil.toSqlDate(prevDate))
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for qry4DsdDeldayUpdate...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch()
      log.debug("End  executeBatch for  qry4DsdDeldayUpdate ...Call=>" + System.currentTimeMillis())

    } catch {
      case sqlE: SQLException => {
        log.error("OIReadGlue() =>   updDsdDeldate() SQL operation is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OIReadGlue() =>  updDsdDeldate() operation is failed:", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (prstIns != null) prstIns.close()
      if (con != null) con.close()
    } //end of try
  } // end of  updDsdDeldate 
    
   def updStkDistDeldate(execId: Long, lbOIEnty: ListBuffer[OIEntity], prevDate: Date) = {
    val con = RootApp.datasource.getConnection()
    var prstIns = con.prepareStatement(qry4StkDistDeldayUpdate)
    log.debug(" qry4DeldayUpdate=> " + qry4StkDistDeldayUpdate)

    try {
      /** Updating the Delivery Dates  */
      lbOIEnty.foreach(art => {
        (art.delDay != null) match {
          case true  => prstIns.setDate(1, DateUtil.toSqlDate(art.delDay))
          case false => prstIns.setNull(1, Types.DATE)
        }

        prstIns.setLong(2, execId) // execution id
        prstIns.setLong(3, art.projID)
        prstIns.setInt(4, art.dcNr)
        prstIns.setDate(5, DateUtil.toSqlDate(prevDate))
        prstIns.addBatch()
      }) //end of foreach

      log.debug("Start  executeBatch for qry4DeldayUpdate...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch()
      log.debug("End  executeBatch for  qry4DeldayUpdate ...Call=>" + System.currentTimeMillis())

    } catch {
      case sqlE: SQLException => {
        log.error("OIReadGlue() =>   updDeldate() SQL operation is failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("OIReadGlue() =>  updDeldate() operation is failed:", e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (prstIns != null) prstIns.close()
      if (con != null) con.close()
    } //end of try
  } // end of  updStkDistDeldate 

  def getExistingSmplDSDOrdInfo(puar: Int, stHierLfd: Int, suppNo:Option[Int], delDate: Date): HashMap[ArtVarGeb, (Long, Int)] = {
    val con = RootApp.datasource.getConnection()
    val pStmt = con.prepareStatement(getsmplDsdOrdArticlesQry)
    var rs: ResultSet = null
    var artMap = HashMap[ArtVarGeb, (Long, Int)]()
    var eksgId = 0
    try {
      log.debug("getExistingSmplDSDOrdInfo() : " + getsmplDsdOrdArticlesQry)
      
      pStmt.setInt(1, stHierLfd)
      pStmt.setInt(2, suppNo.get)
      pStmt.setDate(3, DateUtil.toSqlDate(DateUtil.today))
      pStmt.setDate(4, DateUtil.toSqlDate(delDate))
      pStmt.setInt(5, puar )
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
      if (con != null) con.close()
      if (rs != null) rs.close()
    } //end of finally
    artMap
  } //end of getExistingSmplDSDOrdInfo

  //// SQL QUERIES //////////
  val qry4Storedetails = """
        select  bkz as sid ,bname as st_name from rt_bkz2 where hier_lfd=? and trunc(?)  BETWEEN GUELTIG_AB AND GUELTIG_BIS 
    """

  val qry4FileLoadInfo = """
					select 
						eksg puar
						,file_name fileName
		  				,start_dat  startDate
		  				,end_dat    endDate
						,status status
						,exec_id execId
						,erst_pers_nr createdBy 
		  				, (select  count(*) from zb_upload_error_log b 
                               where 1=1 
                               and b.exec_id = a.exec_id  
                               ) errCnt 
                 ,os_check              
						 from zb_upload_info a
		  				 where 1 = 1
                         and eksg = ?
                         and trunc(start_dat) = ?
		  	"""

  val qry4ErrInfo = """
				select 
				 art_nr  artNr
				,var    varNr
				,gebi_nr gebiNr
   				,sid SID
    			,LIEFER_DAT deliveryDay
    			,LIEF_NR suplrNr
				,error_code errCode
				,process_type processType
				 ,lager_lief_nr dc
				from zb_upload_error_log
				where 1=1 
				and exec_id = ? 
    
    """

  val qry4DateChangeInfo = """
       
          select 
         ART_NR
        ,VAR
        ,GEBI_NR
         ,RT.BKZ SID
          ,LIEFER_DAT 
          ,LIEF_NR 
        ,PROJEKT_XD_ID
        ,PROCESS_TYPE
         ,LAGER_LIEF_NR
         ,CALC_LIEFER_DAT
         ,os_liefer_dat
         ,OS_CHECK 
         ,DC_LIEFER_DAT
         ,STATUS
         ,SUBSYS_ART_NR
         ,EK_PREIS_EUR
         ,DIST_TID
         ,ORD_QTY
         ,ZBU.HIER_LFD  AS HIER_LFD
         ,PROJEKTARTIKEL_XD_ID
        from zb_upload_ord_qty zbu,RT_BKZ2 RT
        where 1=1 
        and zbu.exec_id = ?
        AND ZBU.HIER_LFD=RT.HIER_LFD
        AND TRUNC(SYSDATE) BETWEEN RT.GUELTIG_AB AND RT.GUELTIG_BIS
    
    """
  val qry4DateChangeInfoStock = """
       select 
         ART_NR
        ,VAR
        ,GEBI_NR
        ,LIEFER_DAT 
        ,LIEF_NR 
        ,PROJEKT_XD_ID
        ,PROCESS_TYPE
         ,LAGER_LIEF_NR
         ,CALC_LIEFER_DAT
         ,os_liefer_dat
         ,OS_CHECK 
         ,DC_LIEFER_DAT
         ,STATUS
         ,SUBSYS_ART_NR
         ,EK_PREIS_EUR
         ,DIST_TID
         ,ORD_QTY
         ,ZBU.HIER_LFD  AS HIER_LFD
         ,PROJEKTARTIKEL_XD_ID
        from zb_upload_ord_qty zbu
        where 1=1 
        and zbu.exec_id = ?
    """
  def getTempArtVarGebiSuppQuery(): String = {
    val result = """
  				insert  all into  zb_temp_artvargebi_supp 
				select 
				 ma.art_nr
				,ma.var 
				,ma.gebi_nr 
				,ma.lief_nr
				,ma.sperr_stat
				,ma.hier_lfd 
				,ma.gueltig_ab
				,ma.gueltig_bis
				 from ma_hier_var_gebi_lief_dat ma
				      ,zb_temp_artvargebi zta
				where   1               = 1  
	  			AND  ma.art_nr       = zta.art_nr 
				AND ma.var           = zta.var 
				AND ma.gebi_nr       = zta.gebi_nr 
				AND trunc(sysdate) BETWEEN ma.gueltig_ab AND  ma.gueltig_bis
	  		    AND (  ma.hier_lfd =0 OR  ma.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE  zv.kz_aktiv =1  ) ) 
	  			AND ma.sperr_stat   = 0
                AND  not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
                AND  not exists  (SELECT ats.wert_von  from am_t_steuerung ats  
                                  where to_number(wert_von) = ma.lief_nr
                                    and  upper(dg_name) like '%MDL%'
                                 )
    			"""
    result
  } //end of getTempArtVarGebiSuppQuery

  def getTempArtVarGebiSuppQuery4OMBBXD(): String = {
    val result = """
                insert  all into  zb_temp_artvargebi_supp 
        select 
         ma.art_nr
        ,ma.var 
        ,ma.gebi_nr 
        ,ma.lief_nr
        ,ma.sperr_stat
        ,ma.hier_lfd 
        ,ma.gueltig_ab
        ,ma.gueltig_bis
         from ma_hier_var_gebi_lief_dat ma
              ,zb_temp_artvargebi zta
        where   1               = 1  
          AND  ma.art_nr       = zta.art_nr 
        AND ma.var           = zta.var 
        AND ma.gebi_nr       = zta.gebi_nr 
            AND (  ma.hier_lfd =0 OR  ma.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE  zv.kz_aktiv =1  ) ) 
          AND ma.sperr_stat   =0
                AND  not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
                AND  not exists  (SELECT ats.wert_von  from am_t_steuerung ats  
                                  where to_number(wert_von) = ma.lief_nr
                                    and  upper(dg_name) like '%MDL%'
                                 )
          """
    result
  } //end of getTempArtVarGebiSuppQuery

  def getTempAVGSuppQryWhereClause(suppNo: Int) = {
    if (suppNo != 0) "  and to_number(ma.LIEF_NR) in (" + suppNo + ") " else ""
  }

  /* 
   * Note: Below commented lines are to check supplier MOQ value in ma_hier_var_ek_gebi_lief_dt while getting suppliers list,
   * but in Legacy this check is not available so in new Screen also this check was removed.
   *  */

  def getArtSuppActQryHeadDsd(): String = {
    val result =
      """
         SELECT   distinct
      lief.art_nr             AS artNr
      ,lief.var               AS varNr 
      ,lief.gebi_nr           AS gebiNr
      ,li.lief_nr             AS suppNr 
      ,upper(li.match_name)   AS suppName
      FROM li_lieferant li,  
      li_allg liallg,  
      ma_var_gebi_lief lief,  
      ma_gebinde gebi, 
      ma_hier_var_gebi_lief_dat   sperr , 
      (select  art_nr,var,gebi_nr from ZB_TEMP_ARTVARGEBI)  zta ,
        zb_ma_nww_aufl_dat aufl
      WHERE 1               = 1   
      AND   gebi.art_nr        = lief.art_nr 
      AND gebi.gebi_nr       = lief.gebi_nr 
      AND gebi.kz_ek         = 1 
      
      AND lief.lief_nr       = liallg.lief_nr 
      AND lief.lief_nr       = li.lief_nr 
      AND liallg.loesch_kz   = 0 
      
      AND lief.art_nr        = sperr.art_nr 
      AND lief.var           = sperr.var 
      AND lief.gebi_nr       = sperr.gebi_nr 
      AND lief.lief_nr       = to_number(sperr.lief_nr )
  
      AND lief.art_nr        = zta.art_nr 
      AND lief.var           = zta.var 
      AND lief.gebi_nr       = zta.gebi_nr
      
        AND aufl.art_nr        = zta.art_nr 
      AND aufl.var           = zta.var 
      AND trunc(sysdate) BETWEEN sperr.gueltig_ab AND  sperr.gueltig_bis    ---QC15320
      AND sperr.sperr_stat   <=2
      AND (  sperr.hier_lfd =0 OR  sperr.hier_lfd IN (SELECT zv.hier_lfd FROM zb_vl zv WHERE  zv.kz_aktiv =1  ) ) 
          AND  not exists  (SELECT ats.wert_von  from am_t_steuerung ats  
                                  where to_number(wert_von) = sperr.lief_nr
                                    and  upper(dg_name) like '%MDL%'
                                 )
        
      AND not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = li.lief_nr)
      AND trunc(sysdate) BETWEEN liallg.gueltig_ab AND liallg.gueltig_bis   ---QC15320
      
        --article activation code
        AND aufl.art_nr = sperr.art_nr 
            AND aufl.var =  sperr.var 
            AND aufl.ek_gebi_nr = sperr.gebi_nr
            AND TRUNC(?) BETWEEN aufl.gueltig_ab AND aufl.gueltig_bis
            AND aufl.aktiv_status = 0
            AND aufl.gueltig_kz = 1
            AND (aufl.sperr_stat , aufl.hier_lfd ) =
                    ( SELECT min(sperr_stat), min(hier_lfd) KEEP (dense_rank first ORDER BY sperr_stat) AS min_hier_lfd
                     FROM zb_ma_nww_aufl_dat  a
                     WHERE a.art_nr   = aufl.art_nr 
                     AND a.var        = aufl.var
                     AND a.ek_gebi_nr = aufl.ek_gebi_nr
                     AND TRUNC(sysdate) BETWEEN a.gueltig_ab AND a.gueltig_bis
                     AND a.aktiv_status = 0
                     AND a.gueltig_kz = 1
             AND  a.hier_lfd =aufl.hier_lfd
                     )
      and lief.lief_nr = ?
       
           AND aufl.hier_lfd = ?

         """
    result

  }

  def getArtSuppActQryHead(): String = {
    val result =
      """
			SELECT   distinct
			lief.art_nr             AS artNr
			,lief.var               AS varNr 
			,lief.gebi_nr           AS gebiNr
			,li.lief_nr             AS suppNr 
			,upper(li.match_name)   AS suppName
			FROM li_lieferant li,  
			li_allg liallg,  
			ma_var_gebi_lief lief,  
			ma_gebinde gebi,
    	--	ma_hier_var_ek_gebi_lief_dt mhve,
    		zb_temp_artvargebi_supp  sperr,  
			zb_temp_artvargebi  zta ,
    		zb_ma_nww_aufl_dat aufl
			WHERE 1               = 1   
			AND   gebi.art_nr        = lief.art_nr 
			AND gebi.gebi_nr       = lief.gebi_nr 
			AND gebi.kz_ek         = 1 
			
			AND lief.lief_nr       = liallg.lief_nr 
			AND lief.lief_nr       = li.lief_nr 
			AND liallg.loesch_kz   = 0 
			
			AND lief.art_nr        = sperr.art_nr 
			AND lief.var           = sperr.var 
			AND lief.gebi_nr       = sperr.gebi_nr 
			AND lief.lief_nr       = sperr.lief_nr 
	
			AND lief.art_nr        = zta.art_nr 
			AND lief.var           = zta.var 
			AND lief.gebi_nr       = zta.gebi_nr
      
    		AND aufl.art_nr        = zta.art_nr 
			AND aufl.var           = zta.var 
		--	AND lief.gebi_nr       = mhve.gebi_nr
    	--	AND lief.lief_nr       = mhve.lief_nr
			
			AND not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = li.lief_nr)
			AND trunc(sysdate) BETWEEN liallg.gueltig_ab AND liallg.gueltig_bis   ---QC15320
			AND trunc(sysdate) BETWEEN sperr.gueltig_ab AND  sperr.gueltig_bis    ---QC15320
			AND sperr.sperr_stat   <=2
    		--article activation code
    		AND aufl.art_nr = sperr.art_nr 
            AND aufl.var =  sperr.var 
            AND aufl.ek_gebi_nr = sperr.gebi_nr
            AND TRUNC(sysdate) BETWEEN aufl.gueltig_ab AND aufl.gueltig_bis
            AND aufl.aktiv_status = 0
            AND aufl.gueltig_kz = 1
            AND (aufl.sperr_stat , aufl.hier_lfd ) =
                    ( SELECT min(sperr_stat), min(hier_lfd) KEEP (dense_rank first ORDER BY sperr_stat) AS min_hier_lfd
                     FROM zb_ma_nww_aufl_dat  a
                     WHERE a.art_nr   = aufl.art_nr 
                     AND a.var        = aufl.var
                     AND a.ek_gebi_nr = aufl.ek_gebi_nr
                     AND TRUNC( sysdate ) BETWEEN a.gueltig_ab AND a.gueltig_bis
                     AND a.aktiv_status = 0
                     AND a.gueltig_kz = 1
    				 AND  a.hier_lfd =aufl.hier_lfd
                     )
           AND aufl.hier_lfd = ?

		"""
    result
  } //end of getArtSuppActQryHead

  def getArtSuppActQryHead4OMBBXD(): String = {
    val result =
      """
      SELECT   distinct
      lief.art_nr             AS artNr
      ,lief.var               AS varNr 
      ,lief.gebi_nr           AS gebiNr
      ,li.lief_nr             AS suppNr 
      ,upper(li.match_name)   AS suppName
      FROM li_lieferant li,  
      li_allg liallg,  
      ma_var_gebi_lief lief,  
      ma_gebinde gebi,
      zb_temp_artvargebi_supp  sperr,  
      zb_temp_artvargebi  zta
      WHERE 1               = 1   
      AND   gebi.art_nr        = lief.art_nr 
      AND gebi.gebi_nr       = lief.gebi_nr 
      AND gebi.kz_ek         = 1 
      
      AND lief.lief_nr       = liallg.lief_nr 
      AND lief.lief_nr       = li.lief_nr 
      AND liallg.loesch_kz   = 0 
      
      AND lief.art_nr        = sperr.art_nr 
      AND lief.var           = sperr.var 
      AND lief.gebi_nr       = sperr.gebi_nr 
      AND lief.lief_nr       = sperr.lief_nr 
  
      AND lief.art_nr        = zta.art_nr 
      AND lief.var           = zta.var 
      AND lief.gebi_nr       = zta.gebi_nr
        AND liallg.lief_art not in('I','L')
      
      AND not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = li.lief_nr)
      AND sperr.sperr_stat   =0
    """
    result
  } //end of getArtSuppActQryHead

  def getArtSuppSerchQry(suppNo: Int) = {
    var qry = if (suppNo != 0) getArtSuppQryHeadWhereClause(suppNo)
    qry + getArtSuppQryGroupClause
  }

  def getArtSuppQryHeadWhereClause(suppNo: Int) = { " and to_number(lief.LIEF_NR) in (" + suppNo + ") " }

  def getArtSuppSerchQry4OMBBXD(isPriceUpload: Boolean,delDayFrom: Date, suppNo: Int) = {
    var qry = if (suppNo != 0) getArtSuppQryHeadWhereClause(suppNo)
    if(!isPriceUpload){
      qry += " AND ( (\'" + DateUtil.getQueryDate(delDayFrom) + "\')  BETWEEN trunc(liallg.gueltig_ab) AND trunc(liallg.gueltig_bis)) "}
    qry + getArtSuppQryGroupClause

  } // end getArtSuppSerchQry 

  def getArtSuppQryGroupClause = { " GROUP By li.lief_nr ,li.match_name,lief.art_nr ,lief.var ,lief.gebi_nr " }

  val qry4GetDistTid = """
							select   
							 d.tid as distTid , d.status as storeGroupID , zbv.miab_menge as moq , zbv.vielfach_kz as isMultiple , d.erste_zweite_lief_kz as cutoffTime 
							from     
							  zb_bkz_verteilung zbv                            
							, zb_bestellung d
							where 1=1 
							and d.tid = zbv.tid
							and d.bestell_typ in ('""" + BBST_TYP + """'  , '""" + STAS_TYP + """'  )
							and trunc(bestell_dat ) 		 = trunc(sysdate)
							and d.hier_lfd                   = ? 
							and lager_lief_nr                = ?      
							and projekt_xd_id                = ? 
							and trunc(liefer_dat)            = trunc(?)
							and zbv.projektartikel_xd_id     = ?  
							and rownum < 2 								
    """

  val qry4ExportedProjects = """ select project_xd_id proId,
    									bestell_dat orderDay, 
    									liefer_dat deliveryDay, 
    									lager_lief_nr dcNr,
    									erste_zweite_lief_kz cutoffTime
    								from zb_t_export_steuerung_xd 
    							where EXP_TYP in (4,12) and bestell_dat = trunc(sysdate) """

  /**
   * Query to get the supplier information for the given articles.
   */
  def getArtSuppQryHead(): String = {
    val result =
      """
									SELECT   distinct
									lief.art_nr             AS artNr
									,lief.var               AS varNr 
									,lief.gebi_nr           AS gebiNr
									,li.lief_nr             AS suppNr 
									,upper(li.match_name)   AS suppName
									FROM li_lieferant li,  
									li_allg liallg,  
									ma_var_gebi_lief lief,  
									ma_gebinde gebi, 
									zb_temp_artvargebi_supp  sperr, -----ma_hier_var_gebi_lief_dat sperr 
									zb_temp_artvargebi  zta
									WHERE 1               = 1   
									AND   gebi.art_nr        = lief.art_nr 
									AND gebi.gebi_nr       = lief.gebi_nr 
									AND gebi.kz_ek         = 1 
									
									AND lief.lief_nr       = liallg.lief_nr 
									AND lief.lief_nr       = li.lief_nr 
									AND liallg.loesch_kz   = 0 
									
									AND lief.art_nr        = sperr.art_nr 
									AND lief.var           = sperr.var 
									AND lief.gebi_nr       = sperr.gebi_nr 
									AND lief.lief_nr       = sperr.lief_nr 

									AND lief.art_nr        = zta.art_nr 
									AND lief.var           = zta.var 
									AND lief.gebi_nr       = zta.gebi_nr 
									
									AND not exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = li.lief_nr)
									-- AND trunc(sysdate) BETWEEN liallg.gueltig_ab AND liallg.gueltig_bis   ---QC15320
									-- AND trunc(sysdate) BETWEEN sperr.gueltig_ab AND  sperr.gueltig_bis    ---QC15320
									AND sperr.sperr_stat   = 0
									"""
    result + (if (RootApp.country != null && RootApp.country.trim().equalsIgnoreCase("DE")) " AND liallg.lief_art   !='L' "
    else " AND liallg.lief_art   !='I' ")
    result
  } //end of getArtDCSuppQryHead 

  val query4ArtDCSperrStatus = """
			select null as val  from dual where 1=1 
								and exists ( 	select 1 
								 from ma_hier_zuord_lief_dat ma
				      ,zb_temp_artvargebi zta
				where   1               = 1  
	  			AND  ma.art_nr       = zta.art_nr 
                AND  exists  (SELECT zl.lief_nr from zb_laeger zl  where zl.lief_nr = ma.lief_nr)
  				AND ma.art_nr       			= ?
  				AND to_number(ma.lief_nr)       = ?
  								AND ma.hier_lfd      = ? 
				AND trunc(?) BETWEEN trunc(ma.gueltig_ab) AND  trunc(ma.gueltig_bis)
				  				 
				  ) 
 """
  val orderListQuery = """     
SELECT DISTINCT up.exec_id AS exec_id,
  zb.BESTELL_NR            AS ordNo ,
  zb.bestell_dat           AS ordDay,
  zb.liefer_dat            AS delDay,
  zb.lief_nr               AS suppNo,
  zb.bestell_typ           AS ord_Typ,
  zb.bestell_status        AS ord_status,
  zb.hier_lfd              AS sid ,
  zb.PROJEKT_XD_ID         AS projId,
  upo.DC_LIEFER_DAT       AS dcdeldate
FROM ZB_BESTELLUNG ZB,
  ZB_UPLOAD_INFO UP ,
  zb_upload_ord_qty upo
WHERE ZB.MARKT_BESTELL_XD_ID=UP.EXEC_ID
AND UP.STATUS               ='DONE'
AND TRUNC(UP.ERST_DAT)      =TRUNC(SYSDATE)
AND zb.bestell_status      <> 'EXP'
AND ZB.LIEFER_DAT=UPO.LIEFER_DAT
AND up.exec_id              =upo.exec_id
AND zb.MARKT_BESTELL_XD_ID  =?
AND  upo.ord_qty>0
ORDER BY ORDNO,DELDAY,SID,PROJID
   """

  var orderList4StocDisQuery = """      
  SELECT zb.tid              AS tid ,
  zbv.tid_lief             AS tid_lief ,
  zb.liefer_dat            AS delday ,
  zb.lager_lief_nr         AS dcNo ,
  zbv.art_nr               AS art_nr ,
  zbv.var                  AS var ,
  zbv.gebi_nr              AS gebi_nr ,
  zbv.projektartikel_xd_id AS ProjArtXdID ,
  zb.bestell_typ           AS bestell_typ ,
  zbv.status_export_store ,
  zbv.status_export_mdls
FROM zb_bestellung zb,
  zb_bkz_verteilung ZBV,
  ZB_UPLOAD_INFO UP 
WHERE zb.tid               =zbv.tid
AND TRUNC(zb.bestell_dat)  =TRUNC(sysdate)
AND ZBv.MARKT_BESTELL_XD_ID=UP.EXEC_ID
AND UP.STATUS              ='DONE'
AND TRUNC(UP.ERST_DAT)     =TRUNC(SYSDATE)
AND zbv.akt_menge_1        >0
AND zbv.status_export_store <> 'EPR'
AND zbv.status_export_mdls  <> 'EXP'
AND NOT EXISTS (SELECT 1 FROM zb_upload_error_log b WHERE 1=1 AND b.exec_id = UP.EXEC_ID)
AND zbv.markt_bestell_xd_id = ?
      """

  var qry4DcDeldayUpdate = """
update zb_upload_ord_qty
set DC_LIEFER_DAT = ?
    ,OS_LIEFER_DAT =?
    ,CALC_LIEFER_DAT = ?  
where 1=1
and exec_id = ?
and PROJEKT_XD_ID = ?
and LIEF_NR = ?
and LAGER_LIEF_NR = ?
 and liefer_dat= ?  
   """
    var qry4SDDcDeldayUpdate = """
update zb_upload_ord_qty
set DC_LIEFER_DAT = ?
    ,OS_LIEFER_DAT =?
    ,CALC_LIEFER_DAT = ?  
where 1=1
and exec_id = ?
and PROJEKT_XD_ID = ?
and LIEF_NR is Null
and LAGER_LIEF_NR = ?
 and liefer_dat= ?  
   """

  var qry4DeldayUpdate = """
update zb_upload_ord_qty
set liefer_dat= ? 
where 1=1
and exec_id = ?
and PROJEKT_XD_ID = ?
and LIEF_NR = ?
and LAGER_LIEF_NR = ?
 and trunc(liefer_dat)= trunc(?)  
   """
  var qry4DsdDeldayUpdate = """
update zb_upload_ord_qty
set liefer_dat= ? 
where 1=1
and exec_id = ?
and PROJEKT_XD_ID = ?
and LIEF_NR = ?
and LAGER_LIEF_NR is null
 and trunc(liefer_dat)= trunc(?)  
   """
  var qry4StkDistDeldayUpdate = """
update zb_upload_ord_qty
set liefer_dat= ? 
where 1=1
and exec_id = ?
and PROJEKT_XD_ID = ?
and LIEF_NR is null
and LAGER_LIEF_NR = ?
 and trunc(liefer_dat)= trunc(?)  
   """
  var getsmplDsdOrdArticlesQry = """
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
 ,zb_eksg_xd zbe
  where 1=1 
  AND zb.tid = zlb.tid
  AND zb.eksg_xd_id = zbe.eksg_xd_id
  AND zb.hier_lfd = ?
  AND zb.lief_nr = ?
  AND zb.BESTELL_TYP  = 'DSD'
  AND zb.BESTELL_DAT  = ?
  AND zb.liefer_dat = ?
  AND zb.bestell_status != 'EXP'
  AND zb.PROJEKT_XD_ID is not null
  AND zbe.eksg=?
    """
  
    /* Query tO get MOQ and FACTOR for the  article and Supplier  */
  def artSuppMOQFactorQuery(): String = {
    val suppMoqQry = """
         select   nvl(mhve.miab_menge,1) AS moq
                 ,nvl( mhve.vielf_kz,1)  AS isMultiple 
         from ma_hier_var_ek_gebi_lief_dt mhve
        where 1               = 1      
            and trunc(sysdate) between trunc(mhve.gueltig_ab) and  trunc(mhve.gueltig_bis) 
            and   (   mhve.hier_lfd =0 OR  
                  mhve.hier_lfd IN (SELECT hier_lfd FROM zb_vl WHERE  kz_aktiv =1  ) 
                  ) 
          and  art_nr  = ?
          and  var     = ?
          and  gebi_nr = ?
          and  lief_nr =  ?
          ORDER BY mhve.hier_lfd DESC
      """
    suppMoqQry
  }
  
  val artSupMOQQuery = """
    
    select moq from zb_avg_supplier_moq where 1=1
    and  art_nr  = ?
    and  var     = ?
    and  gebi_nr = ?
    and  lief_nr = ?
    
    """
  
} // end of OIReadGlue 

