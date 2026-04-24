package net.metrosystems.ufm.preordering.entity


import java.sql.CallableStatement
import java.sql.Connection
import java.sql.PreparedStatement
import java.sql.ResultSet
import java.sql.SQLException
import java.text.SimpleDateFormat
import java.util.Date
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import java.math.BigDecimal
import net.metrosystems.ufm.orderschema.entity.OSGroupDefEntity
import net.metrosystems.ufm.ordermaintenance.entity.SuppResultEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.ufm.common.util.UFMUtils
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions._
import java.sql.Types
import net.metrosystems.ufm.storegroup.entity._
import scala.util.control.Breaks.break
import scala.util.control.Breaks.breakable
@serializable
class PreOrderGlue(filterEnty: PreOrderSelFilterEntity) extends DBGlue[PreOrderEntity] {   
  
   log.debug("call Project order Glue")
   
  def defaultMapping = (rs: ResultSet) => {
    val enty = PreOrderEntity(rs.getLong("PREORD_ID"),
      rs.getInt("CURR_WEEK"),
      rs.getString("DEL_DAY_CALC_TYPE"),
      rs.getDate("STORE_SALES_FROM"),
      rs.getDate("STORE_SALES_TO"), //STORE_CAPTURE_FROM
      rs.getDate("STORE_CAPTURE_FROM"), //STORE_CAPTURE_TO
      rs.getDate("STORE_CAPTURE_TO"),
      rs.getString("COT"),
      rs.getString("sales_desc"),
      rs.getString("status"),
      rs.getInt("eksg_xd_id"))
    enty.puar = rs.getInt("eksg")
    enty.fixedstoreDelDays = rs.getString("STORE_DELDAYS")
    enty.fixedPlatformDeldays = rs.getString("DC_DELDAYS")
    enty
  }

  def avg_defaultMapping = (rs: ResultSet) => {
    val moqfactor =  getMoqFactor(rs.getInt("ART_NR"), rs.getInt("VAR"), rs.getInt("EK_GEBI_NR"))
    val enty = PreOrderArticleEntity(rs.getInt("ART_NR"),
      rs.getInt("VAR"),
      rs.getInt("EK_GEBI_NR"),
      "",
      new BigDecimal(rs.getFloat("SPECIAL_PRICE")),
      new BigDecimal(rs.getFloat("BUYING_PRICE")),
      rs.getString("COMMENTS"),
      rs.getInt("TARGET_QTY"),false,rs.getInt("SupNo"))
    enty.pro_art_xd_id = rs.getInt("PROJEKTARTIKEL_XD_ID")
    enty.proj_xd_id = rs.getInt("PROJEKT_XD_ID")
    enty.pro_id = rs.getLong("PREORD_ID")
    enty.pro_avg_id = rs.getLong("PREORD_AVG_ID")
    enty.storeGroupID = Option(rs.getInt("STORE_GRP_ID"))
    enty.BUC = rs.getInt("BUC")
    var max= rs.getInt("maxx").toString
    var _maxBt = true
    if (max != null && max.trim().equals("0")) _maxBt = false
    enty.maxCheck_=(_maxBt)
    moqfactor.foreach(ele=>{
       enty.setMOQ_=(ele._1)
      if(ele._2 == 0){
        enty.setMOQFactor_=(false)
      }
      if(ele._2==1){
        enty.setMOQFactor_=(true)
      }
    })
    
    enty
  }

  def os_group_defaultMapping = (rs: ResultSet) => new OSGroupDefEntity(None, Option(rs.getInt("bkz_grp_xd_id")), rs.getString("bkz_grp_bez"), rs.getString("bkz_grp_kommentar"), _groupType = rs.getString("BKZ_GRP_TYP") match {
    case null | ""                     => ""
    case RootAppConstants.STATUS_ILAND => RootAppConstants.ISLAND_TYP_UI
    case _                             => ""
  })
  
  
   def stg_defaultMapping = (rs: ResultSet) => {
    STGFlatEntity(rs.getInt("eksg_xd_id"),
      rs.getInt("projekt_xd_id"), rs.getInt("hier_lfd"), rs.getInt("group_id"), rs.getString("group_name"), rs.getInt("group_details_id"))
  }
   
   
   def load(id: Int) = _load("", List(id)).head
  def save(entitiy: PreOrderEntity) = {}
  def update(entity: PreOrderEntity) = {}
  def loadAll = _load("", Nil)

  val vl_id = RootApp.vl_id
  val trimmedUserId = if(filterEnty!=null && !filterEnty.userID.equals("") )  UFMUtils.trim(filterEnty.userID, 12)else "UFMADMIN"
  
   /** This method is used to get all project entity's form DB */
  def findAVGProjectList(): ListBuffer[PreOrderArticleEntity] = {
    var result = ListBuffer[PreOrderArticleEntity]()
    val qryForProjects = getAVGList//projectQuery + filterEnty.getWhereClause()
    log.debug("findProjectList using status:" + getAVGList)
    val bffer=(_loadUntyped(qryForProjects, Nil, avg_defaultMapping)).map(ele=>ele.asInstanceOf[PreOrderArticleEntity])
    result = result.++=(bffer.map { ele =>ele.ArtStatus="ADD";ele })   
    result
  } //end of findProjectList
  
  
    /** This method is used to get all project entity's form DB */
  def findProjectList(): ListBuffer[PreOrderEntity] = {
    var result = ListBuffer[PreOrderEntity]()
    val qryForProjects = getList   + (if(filterEnty!=null)filterEnty.getWhereClause() else "")
    log.debug("findProjectList using status:" + qryForProjects)
    result = result.++=(_load(qryForProjects, Nil))  
    result
  } //end of findProjectList
  
  
  def getAllProjects(): ListBuffer[PreOrderEntity] = {
    
      var result = ListBuffer[PreOrderEntity]()
    val qryForProjects = getList   
    log.debug("findProjectList using status:" + qryForProjects)
    result = result.++=(_load(qryForProjects, Nil))  
    result
  }

  /** Insert new project record into zb_projekte_xd */
  def insertParentRecord(modalEntity: PreOrderEntity, con: Connection): Int = {
    var result = 0
    var proId: Long = 0
    var pstmt: PreparedStatement = null
    try {
      proId = getPreOrder_Id(con)
      val puarId = getEksgId(filterEnty.puar, con)
      log.debug(" parentQuery:" + insertPro_Ord_Query)
      pstmt = con.prepareStatement(insertPro_Ord_Query)
      pstmt.setLong(1, proId) //proId
      pstmt.setInt(2, DateUtil.getCurrWeekOftheYear(new Date)) //proName
      pstmt.setString(3, modalEntity.del_day_calc_type) //status
      pstmt.setDate(4, DateUtil.toSqlDate(modalEntity.store_sales_from)) //valid from
      pstmt.setDate(5, DateUtil.toSqlDate(modalEntity.store_sales_to)) //valid to
      pstmt.setDate(6, DateUtil.toSqlDate(modalEntity.store_capure_from)) //valid from
      pstmt.setDate(7, DateUtil.toSqlDate(modalEntity.store_capture_to)) //valid to
      pstmt.setString(8, modalEntity.cot)
      pstmt.setString(9, modalEntity.sales_desc)
      pstmt.setString(10, RootAppConstants.PREPARE)
      pstmt.setInt(11, puarId) //eksg_xd_id    
      pstmt.setString(12, trimmedUserId) //created person
      pstmt.setTimestamp(13, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
      pstmt.setString(14, trimmedUserId) //modified user
      pstmt.setTimestamp(15, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
      pstmt.setString(16, modalEntity.fixedstoreDelDays) // Fixed store Delivery Day
      pstmt.setString(17, modalEntity.fixedPlatformDeldays) // Fixed platform Delivery Day

      /** To execute the query to insert a record*/
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("insertParentRecord  is failed ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertParentRecord  is failed ")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } //end of insertParentRecord
  
  
  
   /** Insert new child avg record into ZB_PRE_ORDER_AVG */
  def insertChild_AVG_Record(modalEntity: PreOrderArticleEntity): (Int, Long) = {
    val con = RootApp.datasource.getConnection()
    var result = 0
    var pro_AVG_Id: Long = 0
    var pstmt: PreparedStatement = null
    try {
      //get project_XD sequence Id
      pro_AVG_Id = getPreOrder_AVG__Id(con)
      val puarId = getEksgId(modalEntity.puar, con)
      log.debug(" childQuery:" + insertquery4preOrderAVG)
      pstmt = con.prepareStatement(insertquery4preOrderAVG)
      pstmt.setLong(1, pro_AVG_Id) //pro_AVG_Id
      pstmt.setLong(2, modalEntity.pro_id) //pro_AVG_Id
      pstmt.setInt(3, modalEntity.artNo) //proName
      pstmt.setInt(4, modalEntity.varNo) //proName
      pstmt.setInt(5, modalEntity.gebiNo) //proName
      pstmt.setInt(6, modalEntity.VK_GEBI_NR) //proName
      pstmt.setLong(7, modalEntity.pro_art_xd_id) //pro_AVG_Id
      pstmt.setLong(8, modalEntity.proj_xd_id) //pro_AVG_Id
      pstmt.setInt(9, modalEntity.storeGroupID.getOrElse(0)) //proName
      pstmt.setFloat(10, modalEntity.specialPrice.toFloat) //proName
      pstmt.setFloat(11, modalEntity.buyingPrice.toFloat) //proName
      pstmt.setString(12, modalEntity.comment) //status
      pstmt.setFloat(13, modalEntity.targetQty.toFloat) //valid from  
      pstmt.setInt(14, modalEntity.supNo)
      pstmt.setNull(15, Types.LONGVARCHAR)
      pstmt.setInt(16, modalEntity.assortType)//type
      pstmt.setString(17, trimmedUserId) //created person
      pstmt.setTimestamp(18, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
      pstmt.setString(19, trimmedUserId) //modified user
      pstmt.setTimestamp(20, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
      pstmt.setInt(21, if(modalEntity.maxCheck) 1 else 0)
      /** To execute the query to insert a record*/
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("insertParentRecord  is failed ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertParentRecord  is failed ")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    (result, pro_AVG_Id)
  } //end of insertParentRecord
  
  def getMoqFactor(artNr:Int,varNr:Int,gebiNr:Int):HashMap[Float,Int] ={
   
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var sum=0f
    var MoqFactor = HashMap[Float,Int]()

    try {
      
      pStmt = con.prepareStatement(qryTogetMoqFactor)
      log.info("qryForGettingMoqFactor :" + qryTogetMoqFactor)
      pStmt.setInt(1,artNr)
      pStmt.setInt(2,varNr)
      pStmt.setInt(3,gebiNr)
      val rs = pStmt.executeQuery()
      while (rs.next()) {
        MoqFactor.+= (rs.getFloat("MOQ") -> rs.getInt("MOQ_FACTOR"))
       
      }
      if(rs !=null) rs.close()
    }catch {
      case sqlE: SQLException => {
        log.error("getMoqFactor() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getMoqFactor() operation is failed ")
        throw e
      }

    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    MoqFactor

  }

  /**
   * Using this method search article add to article block
   */
  def getNewArticles(liArtResEnty: List[ArtResultEntity], existLb: ListBuffer[PreOrderArticleEntity], projEntity: PreOrderEntity): ListBuffer[PreOrderArticleEntity] = {
    var result = ListBuffer[PreOrderArticleEntity]()
    var srNo = 1
    liArtResEnty.distinct.foreach(are => {
      val ref = PreOrderArticleEntity(are.art_no, are.varnr, are.gebi_nr, are.art_bez, new BigDecimal("0"), new BigDecimal("0"), "", 0)
      ref.puar = projEntity.puar
      ref.store_sales_from = projEntity.store_sales_from
      ref.store_sales_to = projEntity.store_sales_to
      ref.store_capture_from = projEntity.store_capure_from
      ref.store_capture_to = projEntity.store_capture_to
      ref.ArtStatus = "NEW"
      ref.storeGroupName=filterEnty.storeGroupName
      ref.storeGroupID=filterEnty.storeGroupID
      ref.pro_id=projEntity.preOrderId
      ref.BUC=are.cbb
      ref.VK_GEBI_NR=getVKGebiNr(are.art_no,are.varnr,are.gebi_nr)
     val MDList: ListBuffer[ArticleInfoEntity]= getMDArticleList4Art(projEntity)
      MDList.filter(_.avg == ref.avg).nonEmpty match {
      case true => {
        val mdArt = MDList.filter(_.avg == ref.avg).head
        ref.artDesc = mdArt.articleDescription
        ref.pro_art_xd_id=mdArt.projektartikelId
        ref.assortType=mdArt.additionalArtInfo.assortType
         ref.proj_xd_id=mdArt.projId.toInt
      }
      case false => //Do nothing 
    }
      result += (ref)
    })

    result.++=(existLb)
  }
  
   def updatePreorderIds(lbDsdOrds: List[PreOrderEntity]): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    pstmt = con.prepareStatement(updateparentRecords)
    try {
      log.debug(" priceUpdQuery=> " + updateparentRecords)
      lbDsdOrds.foreach(dsdEle => {
        /** updating price in zb_lief_bestellung */
        pstmt.setString(1, dsdEle.del_day_calc_type)
        pstmt.setDate(2, DateUtil.toSqlDate(dsdEle.store_sales_from))
        pstmt.setDate(3, DateUtil.toSqlDate(dsdEle.store_sales_to))
        pstmt.setDate(4, DateUtil.toSqlDate(dsdEle.store_capure_from))
        pstmt.setDate(5, DateUtil.toSqlDate(dsdEle.store_capture_to))
        pstmt.setString(6, dsdEle.cot)
        (dsdEle.del_day_calc_type == "FIXED") match {
          case true => {
            pstmt.setString(7, dsdEle.fixedstoreDelDays)
            pstmt.setString(8, dsdEle.fixedPlatformDeldays)
          }
          case false => {
            pstmt.setNull(7, Types.LONGVARCHAR)
            pstmt.setNull(8, Types.LONGVARCHAR)
          }
        }

        /** where Clause  */
        pstmt.setLong(9, dsdEle.preOrderId)

        pstmt.addBatch()
      }) // end of article loop
      val art = pstmt.executeBatch()
      log.debug(" aupdatePreorderIdssuccessfully done .. for ordNr  ")
    } catch {
      case sqlE: SQLException => {
        log.error("updatePreorderIds() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updatePreorderIds() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    result
  } //end of updateDsdPriQtyRecords

  def updatePreorderIdsStatus(lbDsdOrds: List[PreOrderEntity]): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    pstmt = con.prepareStatement(updateStatus)
    try {
      log.debug(" priceUpdQuery=> " + updateStatus)
      lbDsdOrds.foreach(dsdEle => {
        /** updating price in updatePreorderIdsStatus */

        pstmt.setString(1, RootAppConstants.PUBLISH)

        /** To set the auditing fields */
        pstmt.setString(2, filterEnty.userID.takeRight(12))
        pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

        /** where Clause  */
        pstmt.setLong(4, dsdEle.preOrderId)

        pstmt.addBatch()
      }) // end of article loop
      val art = pstmt.executeBatch()
      log.debug(" updatePreorderIdsStatus done .. for ordNr  ")
    } catch {
      case sqlE: SQLException => {
        log.error("updatePreorderIds() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updatePreorderIds() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    result
  } //end of updateDsdPriQtyRecords

  
  
  
  def updateStoreList(lbDsdOrds: List[PreOrderArticleEntity]): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    pstmt = con.prepareStatement(updateStoreList4Qry)
    try {
      var list4stores=getSTGFlatInfo4Pre()
      log.debug(" priceUpdQuery=> " + updateStoreList4Qry)
      lbDsdOrds.foreach(dsdEle => {
        
         val stores=list4stores.filter { ele => ele.stgId== dsdEle.storeGroupID.getOrElse(0)}.map(_.hierLfd.toString()).mkString(",")
        
        
        /** updating price in updatePreorderIdsStatus */

        pstmt.setString(1, stores)

        /** To set the auditing fields */
        pstmt.setString(2, filterEnty.userID.takeRight(12))
        pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

        /** where Clause  */
        pstmt.setLong(4, dsdEle.pro_avg_id)
        pstmt.setInt(5, dsdEle.storeGroupID.getOrElse(0))
        pstmt.addBatch()
      }) // end of article loop
      val art = pstmt.executeBatch()
      log.debug(" updatePreorderIdsStatus done .. for ordNr  ")
    } catch {
      case sqlE: SQLException => {
        log.error("updatePreorderIds() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updatePreorderIds() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    result
  } //end of updateDsdPriQtyRecords
  
  
   
  def updateStoreList4FixedArticles(lbDsdOrds: List[PreOrderPublishEntity]): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    pstmt = con.prepareStatement(updateStoreList4Qry)
    try {
      var list4stores=getSTGFlatInfo4Pre()
      /* update zb_pre_order_avg set 
                         store_list=?
                          ,AEND_PERS_NR =?
,LETZ_AEND_DAT=?
                          
            where  1          = 1 
            and  PREORD_AVG_ID      = ? 
            and store_grp_id=?*/
      log.debug(" priceUpdQuery=> " + updateStoreList4Qry)
      lbDsdOrds.foreach(dsdEle => {
        
         val stores=list4stores.filter { ele => ele.stgId== dsdEle.store_grp_id}.map(_.hierLfd.toString()).mkString(",")
        
        
        /** updating price in updatePreorderIdsStatus */

        pstmt.setString(1, stores)

        /** To set the auditing fields */
        pstmt.setString(2, filterEnty.userID.takeRight(12))
        pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

        /** where Clause  */
        pstmt.setLong(4, dsdEle.preOrd_avg_id)
        pstmt.setInt(5, dsdEle.store_grp_id.toInt)
        pstmt.addBatch()
      }) // end of article loop
      val art = pstmt.executeBatch()
      log.debug(" updatePreorderIdsStatus done .. for ordNr  ")
    } catch {
      case sqlE: SQLException => {
        log.error("updatePreorderIds() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updatePreorderIds() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    result
  } //end of updateDsdPriQtyRecords
  
  
  
  /** Delete the selected project */
  def deleteProject(pre_ord_Id: String): Int = {
    var result = 0
    val con = RootApp.datasource.getConnection()
    var pstmProArtVl: PreparedStatement = null
    var pstmtProArt: PreparedStatement = null
    var pstmtProVl: PreparedStatement = null
    var pstmtPro: PreparedStatement = null
    try {
      pstmProArtVl = con.prepareStatement(delPreOrderParent(pre_ord_Id)) //ZB_PROJEKT_ART_VL_XD
      result = pstmProArtVl.executeUpdate()

    } catch {
      case sqlE: SQLException => {
        log.error("deleteProject() SQL operation is failed ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("deleteProject() operation is failed ")
        result = -1
        throw e
      }
    } finally {
      if (pstmProArtVl != null) pstmProArtVl.close()
      if (pstmtProArt != null) pstmtProArt.close()
      if (pstmtProVl != null) pstmtProVl.close()
      if (pstmtPro != null) pstmtPro.close()
      if (con != null) con.close()
    }
    result
  }

  /** getting selected Project Information.*/
  def findProInfoById(projId: Long): PreOrderEntity = {
    log.debug(" findProInfoById  called....")
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var enty: PreOrderEntity = null
    val con = RootApp.datasource.getConnection()
    try {
      val pstmt = con.prepareStatement(getProbyId)
      log.debug(" findProInfoById => " + getProbyId)
      pstmt.setLong(1, projId)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        enty = PreOrderEntity(rs.getLong("PREORD_ID"),
          rs.getInt("CURR_WEEK"),
          rs.getString("DEL_DAY_CALC_TYPE"),
          rs.getDate("STORE_SALES_FROM"),
          rs.getDate("STORE_SALES_TO"), //STORE_CAPTURE_FROM
          rs.getDate("STORE_CAPTURE_FROM"), //STORE_CAPTURE_TO
          rs.getDate("STORE_CAPTURE_TO"),
          rs.getString("COT"),
          rs.getString("sales_desc"),
          rs.getString("status"),
          rs.getInt("eksg_xd_id"))
      }
    } catch {
      case e: Exception => {
        log.error("Export to CB Opertion Failed", e)
        log.error(e.getMessage(), e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    enty
  } //end of findProInfoById 
  
  val getProbyId = """
                 select PREORD_ID,CURR_WEEK,DEL_DAY_CALC_TYPE,STORE_SALES_FROM,STORE_SALES_TO,STORE_CAPTURE_FROM,STORE_CAPTURE_TO,COT,sales_desc,status,eksg_xd_id
  from ZB_PRE_ORDER
                  where  PREORD_ID = ?
    
               """

  /** Delete the selected project */
  def deleteAVGProject(pre_ord_AVG__Id: String): Int = {
    var result = 0
    val con = RootApp.datasource.getConnection()
    var pstmProArtVl: PreparedStatement = null
    var pstmtProArt: PreparedStatement = null
    var pstmtProVl: PreparedStatement = null
    var pstmtPro: PreparedStatement = null
    try {
      pstmProArtVl = con.prepareStatement(delPreOrderAVG(pre_ord_AVG__Id)) //ZB_PROJEKT_ART_VL_XD
      result = pstmProArtVl.executeUpdate()

    } catch {
      case sqlE: SQLException => {
        log.error("deleteAVGProject() SQL operation is failed ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("deleteAVGProject() operation is failed ")
        result = -1
        throw e
      }
    } finally {
      if (pstmProArtVl != null) pstmProArtVl.close()
      if (pstmtProArt != null) pstmtProArt.close()
      if (pstmtProVl != null) pstmtProVl.close()
      if (pstmtPro != null) pstmtPro.close()
      if (con != null) con.close()
    }
    result
  }

   /** Insert new project into DB*/
  def newProject(modalEntity: PreOrderEntity): Int = {
    var result = 0
    var proId = 1l
    val con = RootApp.datasource.getConnection()
    try {  
      // inserting new project in zb_projekte_xd
      result = insertParentRecord(modalEntity, con) //parentInfo contains  result, projectId
    } catch {
      case sqlE: SQLException => {
        log.error("insertNewProject  is failed ")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertNewProject  is failed ")
        result = -1
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    result
  } //end of insertInProject_XD

  /** to get new Sequence Id for insert a new record in project table  */
  def getPreOrder_Id(con: Connection): Long = {
    val pStmt = con.prepareStatement("SELECT ZB_PRE_ORDER_SEQ.NEXTVAL as preorder_id FROM dual")
    var rs: ResultSet = null
    var project_id = 0
    try {
      log.debug("getPreOrder_Id() : SELECT ZB_PRE_ORDER_SEQ.NEXTVAL as preorder_id FROM dual")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        project_id = rs.getInt("preorder_id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getPreOrder_Id()  failed:", sqlE)
      }
      case e: Exception => {
        log.error("getPreOrder_Id()  failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    project_id
  } //end of getPreOrder_Id
  
  /** to get new Sequence Id for insert a new record in project table  */
  def getPreOrder_AVG__Id(con: Connection): Long = {
    val pStmt = con.prepareStatement("SELECT ZB_PRE_ORDER_AVG_SEQ.NEXTVAL as preorder_AVG__id FROM dual")
    var rs: ResultSet = null
    var project_AVG__id = 0
    try {
      log.debug("getPreOrder_Id() : SELECT ZB_PRE_ORDER_AVG_SEQ.NEXTVAL as preorder_AVG__id FROM dual")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        project_AVG__id = rs.getInt("preorder_AVG__id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getPreOrder_AVG__Id()  failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("getPreOrder_AVG__Id()  failed:" ,e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    project_AVG__id
  } //end of getPreOrder_AVG__Id
  
  
  
  /**Get EksgId by using puar */
  def getEksgId(puar: Int,con:Connection=null): Int = {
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
        log.error("getEksgId() operation is  failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:" ,e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      
    } //end of finally
    eksgId
  } //end of getEksgId
  
 
  
  def getDates(art:PreOrderArticleEntity,salesDayFrom:Date,SalesDayTo:Date): String = {
    val con = RootApp.datasource.getConnection()
    var stmt: CallableStatement = null
    stmt = con.prepareCall("{? = call zb020k01.GET_LIEFDATS_LIST(trunc(?),trunc(?), ?,?, ?)}")
    var rs: ResultSet = null
    var eksgId: String = ""
    try {
      log.debug("getEksgId() : select zb020k01.GET_LIEFDATS_LIST(trunc(?),trunc(?), ?,?, ?) as dates from dual")

      stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      stmt.setDate(2, DateUtil.toSqlDate(salesDayFrom))
      stmt.setDate(3, DateUtil.toSqlDate(SalesDayTo))
      stmt.setInt(4, art.avg.artNo)
      stmt.setInt(5, art.avg.varNo)
      stmt.setInt(6, art.avg.gebNo)

      // Execute the procedure call 
      stmt.execute()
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
      if (con != null) con.close()
      
    } //end of finally
    
  } //end of getEksgId

  def insertFixedDelDays(art: PreOrderArticleEntity, deliveryDays: List[(Date, Date)]): Int = {
    val con = RootApp.datasource.getConnection()
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(insertFixedDeliveryDays)
    log.debug(" inserting Fixed store and dc deldays :" + insertFixedDeliveryDays)
    try {
      deliveryDays.foreach(eleArt => {
        pstmt.setLong(1, art.pro_avg_id)
        pstmt.setDate(2, DateUtil.toSqlDate(eleArt._1))
        pstmt.setDate(3, DateUtil.toSqlDate(eleArt._2))
        pstmt.setString(4, trimmedUserId) //created person
        pstmt.setTimestamp(5, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
        pstmt.setString(6, trimmedUserId) //modified user
        pstmt.setTimestamp(7, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      log.debug(" inserting  fixed delivery days successfully  done .. for articles  ")
      result
    } catch {
      case sqlE: SQLException => {
        log.error("insertFixedDelDays() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertFixedDelDays() operation is failed:", e)
        result = -1
        throw e
      }

    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
  } //end of updateDsdPriQtyRecords
  
  

  def getEksgId4Puar(puar: Int): Int = {
      val con = RootApp.datasource.getConnection()
    val pStmt = con.prepareStatement("select eksg from zb_eksg_xd where eksg_xd_id = ?")
    var rs: ResultSet = null
    var eksg = 0
    try {
      log.debug("getEksg() : select eksg from zb_eksg_xd where eksg_xd_id = ?")

      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        eksg = rs.getInt("eksg")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getEksgId() operation is  failed:" ,sqlE)
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:" ,e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
      
    } //end of finally
    eksg
  } //end of getEksgId
  /**
   * **************************************************************
   * To load all the Groups without related GroupStores
   */
  def loadGroups(): List[OSGroupDefEntity] = {
    val con = RootApp.datasource.getConnection()
    var liResult: List[OSGroupDefEntity] = Nil
    try {
      val stmnt = con.prepareStatement("select BKZ_GRP_XD_ID,BKZ_GRP_BEZ,BKZ_GRP_KOMMENTAR, BKZ_GRP_TYP from zb_bkz_grp_xd")
      val rs = stmnt.executeQuery()
      while (rs.next()) {
        liResult ::= os_group_defaultMapping(rs)
      } //end of while
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("LoadGroups is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("LoadGroups is failed:", e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try

    liResult
  } //end of loadGroups   
   /** This method is used to get all project entity's form DB */
  def findAVGProjectLisByPro_Idt(pro_Id:Long): ListBuffer[PreOrderArticleEntity] = {
    var result = ListBuffer[PreOrderArticleEntity]()
    val qryForProjects = getAVGListById(pro_Id.toString)
    log.debug("findProjectList using status:" + getAVGList)
    val bffer=(_loadUntyped(qryForProjects, Nil, avg_defaultMapping)).map(ele=>ele.asInstanceOf[PreOrderArticleEntity])
    result = result.++=(bffer.map { ele =>ele.ArtStatus="ADD";ele })   
    result
  } //end of findProjectList
	
  /** to check already del date entry inserted for preord avg id */
  def findDelDateEntryAlreadyExists(articles:String):Boolean ={
    var delDateEntryExists = false
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    
    pStmt = con.prepareStatement("""select count(*) count from ZB_PRE_ORDER_AVG_DELDAYS where PREORD_AVG_ID in (""" + articles + """)""")
    rs = pStmt.executeQuery()
    while (rs.next()) {
        if( rs.getInt("count")>0) delDateEntryExists =true
       }
    delDateEntryExists
  }
  
  
  /**
   * To get supplier entities from In memory
   */
  def getSupplierList(modalEntity: PreOrderArticleEntity) = {

    var con: Connection = null
    var supList = ListBuffer[SuppResultEntity]()

    log.debug("Start getMDArticleList ...Call in getSupplierList")
    val mdArtList = getMDArticleList(modalEntity)
    log.debug("End getMDArticleList ...Call in getSupplierList")

    var prstIns: PreparedStatement = null

    var prstTempIns: PreparedStatement = null
    var prst: PreparedStatement = null

    try {
      con = RootApp.datasource.getConnection()
      con.setAutoCommit(false)
      prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var ,gebi_nr ) values( ?,?,? )")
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
      val frt = if (modalEntity.filterEntySupNo != "" && modalEntity.filterEntySupNo != null) modalEntity.filterEntySupNo.toInt else 0
      val tempInsQry = getTempArtVarGebiSuppQuery() + getTempAVGSuppQryWhereClause(if (modalEntity.filterEntySupNo != "" && modalEntity.filterEntySupNo != null) modalEntity.filterEntySupNo.toInt else 0)
      prstTempIns = con.prepareStatement(tempInsQry)
      log.debug("getTempArtVarGebiSuppQuery() :" + tempInsQry)

      log.debug("Start  tempArtVarGebiSuppQuery...Call=>" + System.currentTimeMillis())
      prstTempIns.execute()
      log.debug("End  tempArtVarGebiSuppQuery...  Call=>" + System.currentTimeMillis())

      /** Prepare the artikel and supplier query by taking the selected input */
      val frht = if (modalEntity.filterEntySupNo != "" && modalEntity.filterEntySupNo != null) modalEntity.filterEntySupNo.toInt else 0
      val artSuppQuery = getArtSuppQryHead() + getArtSuppSerchQry(modalEntity.ordDate, frht, modalEntity.filterEntySupName)

      log.debug("Query for Article  Supplier from master tables Info:" + artSuppQuery)
      val prst = con.prepareStatement(artSuppQuery.toString())

      prst.setInt(1, modalEntity.artNo)
      prst.setInt(2, modalEntity.varNo)
      prst.setInt(3, modalEntity.gebiNo)

      log.debug("Start  artSuppQuery ...Call=>" + System.currentTimeMillis())
      val rs = prst.executeQuery()
      log.debug("End  artSuppQuery ...  Call=>" + System.currentTimeMillis())

      while (rs.next()) {
        //Supplier list entities 
        supList += SuppResultEntity(rs.getInt("suppNr"), rs.getString("suppName"))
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
        con.rollback()
        throw e
      }
    } finally {
      if (prstTempIns != null) prstTempIns.close()
      if (prstIns != null) prstIns.close()
      if (prst != null) prst.close()
      if (con != null) con.close()
    } //end of try
    supList.toList.distinct
  } //end of getSupplierList

  /**
   * **************************************************************
   * To load all the Groups related to given project, order date and order type.
   */
  def loadGroups(projId: Int, ordDate: Date, ordType: String): List[OSGroupDefEntity] = {

    val con = RootApp.datasource.getConnection()
    var liResult: List[OSGroupDefEntity] = Nil
    try {
      val stmnt = con.prepareStatement(sbStGrpsForProjectsAndType)
      stmnt.setInt(1, projId)
      stmnt.setDate(2, DateUtil.toSqlDate(ordDate))
      stmnt.setString(3, ordType)
      log.info("projId, ordDate, ordType:[ " + projId + ", " + ordDate + "," + ordType + " ]" + " Qry:" + sbStGrpsForProjectsAndType)
      val rs = stmnt.executeQuery()
      while (rs.next()) {
        liResult ::= os_group_defaultMapping(rs)
      } //end of while

      if (rs != null) rs.close()
      if (stmnt != null) stmnt.close()
    } catch {
      case sqlE: SQLException => {
        log.error("LoadGroups is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("LoadGroups is failed:", e)
        throw e
      }
    } finally {     
      if (con != null) con.close()
    } //end of try

    liResult
  } //end of loadGroups
  
  
  /*get article list from In memory */
  def getMDArticleList(modalEntity:PreOrderArticleEntity) = {
    /** Get the In Memory Article Information */
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    try {
      Option(modalEntity) match {
        case Some(filter) => {
          mdArtList = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(if(modalEntity.store_sales_from==null)new Date else modalEntity.store_sales_from).values.toList).filter(_.eksg == filterEnty.puar)
          if (modalEntity.proj_xd_id != 0l) {
            mdArtList = mdArtList.filter(_.projId == modalEntity.proj_xd_id)
          }
        }
        case None => /* Nothing to do*/
      }// end of match 
      
    } catch {
      case e: Exception => {
        log.debug(" In Memory Article  Failed:" + e)
        throw new Exception("  In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArtList.size)

    mdArtList
  } //end of getMDArticleList  

  
  def getMDArticleList4Art(modalEntity:PreOrderEntity) = {
    /** Get the In Memory Article Information */
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    try {
      Option(modalEntity) match {
        case Some(filter) => {
         mdArtList = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(if(modalEntity.store_sales_from==null)new Date else modalEntity.store_sales_from).values.toList).filter(_.eksg == filterEnty.puar)
          if (filterEnty.projektID != 0l) {
            mdArtList = mdArtList.filter(_.projId == filterEnty.projektID)
          }
        }
        case None => /* Nothing to do*/
      }// end of match 
      
    } catch {
      case e: Exception => {
        log.debug(" In Memory Article  Failed:" + e)
        throw new Exception("  In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArtList.size)

    mdArtList
  } //end of getMDArticleList  
  
  def getTargetQtyMaxCheck(eksg:Int,artNr:Int,varNr:Int,gebiNr:Int,Pid:Long):HashMap[Float,Int] ={
   
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var sum=0f
    var TargetMax = HashMap[Float,Int]()
    val eksg_xd_id = getEKSGXDID(con,eksg)
    
    try {
      
      pStmt = con.prepareStatement(qryForgetTargetQtyMaxCheck)
      log.info("qryForGettinggetQuantitiesPreOrder :" + qryForgetTargetQtyMaxCheck)
      pStmt.setInt(1,eksg_xd_id)
      pStmt.setInt(2,artNr)
      pStmt.setInt(3,varNr)
      pStmt.setInt(4,gebiNr)
      pStmt.setLong(5,Pid)
      val rs = pStmt.executeQuery()
      while (rs.next()) {
        TargetMax.+= (rs.getFloat("Target") -> rs.getInt("maxcheck"))
       
      }
      if(rs !=null) rs.close()
    }catch {
      case sqlE: SQLException => {
        log.error("getQuantitiesPreOrd() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getQuantitiesPreOrd() operation is failed ")
        throw e
      }

    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    TargetMax

  }
  
  def getEKSGXDID(con: Connection,eksg:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var eksg_xd_id=0
    try {
      pStmt = con.prepareStatement(" select eksg_xd_id from zb_eksg_xd where eksg = ? ")
     
      pStmt.setInt(1,eksg)
      rs = pStmt.executeQuery()
      
      while (rs.next()) {
             
                 eksg_xd_id = rs.getInt("EKSG_XD_ID")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getEKSGXDID:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getEKSGXDID:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    eksg_xd_id
 }
  
  
    def updatePreOrderPriQtyRecords(lbDsdOrds: ListBuffer[PreOrderArticleEntity], filterEnty: PreOrderSelFilterEntity): Int = {
        val con = RootApp.datasource.getConnection()
    var result = 0
    var pstmt: PreparedStatement = null
    pstmt = con.prepareStatement(updateArticleRecords)
    try {
      log.debug(" priceUpdQuery=> " + updateArticleRecords)
      lbDsdOrds.foreach(dsdEle => {
        /** updating price in zb_lief_bestellung */
        pstmt.setBigDecimal(1,new BigDecimal( dsdEle.specialPrice.toString())) // new price update
        pstmt.setBigDecimal(2, new BigDecimal( dsdEle.buyingPrice.toString())) // new price update in euros
        pstmt.setBigDecimal(3, new BigDecimal(dsdEle.targetQty.toString())) // new qty update
        pstmt.setString(4, dsdEle.comment)
        pstmt.setInt(5, dsdEle.supNo)
        /** To set the auditing fields */
        pstmt.setString(6, filterEnty.userID.takeRight(8))
        pstmt.setTimestamp(7, DateUtil.utilDateToSqlTimestamp(new Date()))
        pstmt.setInt(8, if(dsdEle.maxCheck) 1 else 0)
        /** where Clause  */
        pstmt.setLong(9, dsdEle.pro_avg_id)
      
        pstmt.addBatch()
      }) // end of article loop
      pstmt.executeBatch()
      log.debug(" article Price/Qty Update successfully done .. ")
    } catch {
      case sqlE: SQLException => {
        log.error("updateChildDsdPriQtyRecords() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateChildDsdPriQtyRecords() operation is failed:", e)
        result = -1
        throw e
      }
    } finally {
      /** do finally operations */
      if (pstmt != null) pstmt.close()
      if(con!=null)con.close()
    } //end of try
    result
  } //end of updateDsdPriQtyRecords
    
       /**
   * *************************************************************
   * To load all the fixed Store and Dc delivery to Update for articles.
   */
  def loadFixedDeliverDays(preOrd_id:Long): (ListBuffer[PreOrderPublishEntity],Boolean) ={
    var flag = false
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val fixedList = new ListBuffer[PreOrderPublishEntity]()
     log.debug(" Loading Fixed store and dc deldays :" + loadFixedDeliveryDays)
     try {
      pStmt = con.prepareStatement(loadFixedDeliveryDays)
      pStmt.setLong(1,preOrd_id)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        fixedList.append(PreOrderPublishEntity(rs.getLong("PREORD_ID"),
          rs.getLong("PREORD_AVG_ID"),
          rs.getDate("STORE_SALES_FROM"),
          rs.getDate("STORE_SALES_TO"),
          rs.getString("STORE_DELDAYS"),
          rs.getString("DC_DELDAYS"),
          rs.getLong("STORE_GRP_ID")))
          flag= true;
      } //end of while
      flag
     }catch {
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
    } //end of try
    (fixedList,flag)
    
  } //end of loadGroups

 def insertFixedDelDays4Fixed( deliveryDays: ListBuffer[PreOrderPublishEntity]):Int={
      val con = RootApp.datasource.getConnection()
      var result = 0
      var flag:Boolean=false
     var pstmt: PreparedStatement = null
      pstmt = con.prepareStatement(insertFixedDeliveryDays4FixedQuery)
     log.debug(" inserting Fixed store and dc deldays :" + insertFixedDeliveryDays4FixedQuery)
     try{
       deliveryDays.distinct.foreach(eleArt => {
           eleArt.getSalesDaysList.foreach(eleSalesdays =>{
             flag=false
            breakable 
            {
              eleArt.getStoreDCDeldayList.distinct.foreach{eleDeliverList =>{
      
               if(eleSalesdays.after(eleDeliverList._1)){
                 flag=true
                pstmt.setLong(1, eleArt.preOrd_avg_id)
                pstmt.setDate(2, DateUtil.toSqlDate(eleSalesdays)) 
                pstmt.setDate(3, DateUtil.toSqlDate(eleDeliverList._1))
                pstmt.setDate(4, DateUtil.toSqlDate(eleDeliverList._2 ))
                pstmt.setLong(5, Types.NULL)
                pstmt.setLong(6, Types.NULL)
                pstmt.setString(7, trimmedUserId) //created person
                pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date())) //creation date
                pstmt.setString(9, trimmedUserId) //modified user
                pstmt.setTimestamp(10, DateUtil.utilDateToSqlTimestamp(new Date())) //modified date
                pstmt.setInt(11, 0)
                pstmt.addBatch()
                if(flag==true){
                  break
                }
                
               }
              
           }
              }    
           }
         })
       })
       pstmt.executeBatch()
      log.debug(" inserting  fixed delivery days successfully  done .. for articles  ")
      result
     }catch{
       case sqlE: SQLException => {
        log.error("insertFixedDelDays() SQL operation is failed:", sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertFixedDelDays() operation is failed:", e)
        result = -1
        throw e
      }
     }finally{/** do finally operations */
      if (pstmt != null) pstmt.close()
      if(con!=null)con.close()
    } //end of try
  } //end of insertFixedDelDays1
 
 
 
 
 def getSTGFlatInfo4Pre() = {
   var list=List[STGFlatEntity]()
   try{
    val params = (if (filterEnty.puar != 0) filterEnty.puar else 1) :: Nil
    log.info(getSTGInfoQry4Pre + params.mkString(","))
    // val bffer=(_loadUntyped(qryForProjects, Nil, avg_defaultMapping)).map(ele=>ele.asInstanceOf[PreOrderArticleEntity])
    list = _loadUntyped(getSTGInfoQry4Pre,Nil,stg_defaultMapping).map(ele=>ele.asInstanceOf[STGFlatEntity])
   }catch {
      case sqlE: SQLException => log.error("getSTGFlatInfo() operation is  failed:", sqlE)
      case e: Exception       => log.error("getSTGFlatInfo() operation is  failed:", e)
    }
    list
  } // end of getSTGFlatInfo()
  
 
 
 
 def getVKGebiNr(artNr:Int, varNr:Int, gebiNr:Int)={
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var vkGebiNr= gebiNr
    var con:Connection = null
    try{
      con=RootApp.datasource.getConnection() 
      pStmt = con.prepareStatement("select zb300k01.getVkGebiNr(?,?,?,trunc(sysdate)) vkgebinr from dual")
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, varNr)
      pStmt.setInt(3, gebiNr)
     
      rs = pStmt.executeQuery()
      if (rs.next()) vkGebiNr =rs.getInt("vkgebinr")
      
    }
    catch {
      case sqlE: SQLException => {
        log.error("getVKGebiNr() has failed")
        
      }
      case e: Exception => {
        log.error("getVKGebiNr() has failed")
       
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if(con!=null)con.close
    } //end of finally
    vkGebiNr
  }

  var sbStGrpsForProjectsAndType = """
    SELECT DISTINCT bkz_grp_xd_id, bkz_grp_bez, bkz_grp_kommentar, bkz_grp_typ
           FROM zb_bkz_grp_xd gr, zb_bestellung zb
          WHERE 1 = 1
            AND gr.bkz_grp_xd_id = zb.status
            AND zb.projekt_xd_id = ?            
            AND zb.bestell_dat   = ?
            AND zb.bestell_typ   = ?            
    """
  
  
  
  /**
   * Query tO insert new preOrder into zb_projekte_xd
   */
  val insertPro_Ord_Query = """insert into ZB_PRE_ORDER 
                (
              PREORD_ID
              ,CURR_WEEK
              ,DEL_DAY_CALC_TYPE
              ,STORE_SALES_FROM
              ,STORE_SALES_TO
              ,STORE_CAPTURE_FROM
              ,STORE_CAPTURE_TO
              ,COT
              ,SALES_DESC
              ,STATUS
              ,EKSG_XD_ID
              ,ERST_PERS_NR
              ,ERST_DAT
              ,AEND_PERS_NR
              ,LETZ_AEND_DAT
              ,STORE_DELDAYS
              ,DC_DELDAYS
                           )  
              values (
                  ?  --PREORD_ID_seqid
                   ,?  --CURR_WEEK
                           ,?  --DEL_DAY_CALC_TYPE
                  ,trunc(?)  --STORE_SALES_FROM
                  ,trunc(?)  --STORE_SALES_TO
                   ,trunc(?)  -- STORE_CAPTURE_FROM
                   ,trunc(?)  --STORE_CAPTURE_TO
                   ,?  --COT
                   ,? --SALES_DESC
                   ,? --STATUS
                   ,? --EKSG_XD_ID
                   ,?  --CreatedPerson
                   ,?  --creation date 
                   ,?  --last modified person
                   ,?  --LastModified date
                   ,?  --Store_DelDays
                   ,?  --Dc_DelDays
                   
                   
                     )  """
  /**
   * Query tO insert new preOrder into zb_projekte_xd
   */
  
 val insertquery4preOrderAVG= """
    insert into ZB_PRE_ORDER_AVG 
                (
              preord_avg_id
              ,preord_id
              ,art_nr
              ,var
              ,ek_gebi_nr
              ,vk_gebi_nr
              ,projektartikel_xd_id
              ,projekt_xd_id
              ,store_grp_id
              ,special_price
              ,buying_price
              ,comments
              ,target_qty  
              ,PREFERRED_LIEF_NR 
              ,STORE_LIST
             ,PROJ_TYP
              ,erst_pers_nr
                    ,erst_dat
              ,aend_pers_nr
                    ,letz_aend_dat
                    ,max_limit
              ) 
              values (
                   ?  --preord_avg_id
                            ,?  --preord_id
                          ,?  --art_nr
                          ,?  -- var
                    ,?  --ek_gebi_nr
                          ,?  --vk_gebi_nr
                   ,?  --projektartikel_xd_id
                   ,?  --projekt_xd_id
                   ,?  --store_grp_id
                   ,?--special_price
                           ,?  --buying_price
                           ,? --comments
                           ,?--target_qty
                           ,?--supplier
                          ,?--storeGroupId
                          ,?--type
                   ,?  --CreatedPerson
                   ,?  --creation date 
                   ,?  --last modified person
                   ,?  --LastModified date
                   ,?             
                     )"""
  
  
  
  
  val getList="""
   select PREORD_ID,CURR_WEEK,DEL_DAY_CALC_TYPE,STORE_SALES_FROM,STORE_SALES_TO,STORE_CAPTURE_FROM,STORE_CAPTURE_TO,COT,sales_desc,status,pre.eksg_xd_id,ek.eksg,STORE_DELDAYS,DC_DELDAYS
  from ZB_PRE_ORDER pre,zb_eksg_xd ek  where pre.eksg_xd_id=ek.eksg_xd_id"""
 
  val getAVGList="""
    select distinct  AVG.PREORD_AVG_ID,
  AVG.PREORD_ID,
  AVG.ART_NR,AVG.VAR,AVG.EK_GEBI_NR
  ,AVG.PROJEKTARTIKEL_XD_ID,AVG.PROJEKT_XD_ID,AVG.STORE_GRP_ID,AVG.SPECIAL_PRICE,AVG.BUYING_PRICE,AVG.COMMENTS,
  AVG.TARGET_QTY,gebi1.gebi as BUC 
  ,AVG.PREFERRED_LIEF_NR as SupNo
  ,AVG.MAX_LIMIT as maxx
  from ZB_PRE_ORDER_AVG AVG, ma_gebinde gebi1 
  where avg.art_nr=gebi1.art_nr and avg.ek_gebi_nr=gebi1.gebi_nr"""
  
  def  getAVGListById(id:String)="""
   select distinct  AVG.PREORD_AVG_ID,
  AVG.PREORD_ID,
  AVG.ART_NR,AVG.VAR,AVG.EK_GEBI_NR
  ,AVG.PROJEKTARTIKEL_XD_ID,AVG.PROJEKT_XD_ID,AVG.STORE_GRP_ID,AVG.SPECIAL_PRICE,AVG.BUYING_PRICE,AVG.COMMENTS,
  AVG.TARGET_QTY,gebi1.gebi as BUC 
  ,AVG.PREFERRED_LIEF_NR as SupNo
  ,AVG.MAX_LIMIT as maxx
  from ZB_PRE_ORDER_AVG AVG, ma_gebinde gebi1 
  where avg.art_nr=gebi1.art_nr and avg.ek_gebi_nr=gebi1.gebi_nr
  and PREORD_ID= """+id+""
  
  
  
  /**
   * Query tO delete project articles saleslines
   */
  def  delPreOrderParent(ids:String) = """ 
                delete ZB_PRE_ORDER  where PREORD_ID in 
                
      (
                  """+ids+""")"""
                  
                  
                  
                   /**
   * Query tO delete project articles saleslines
   */
  def  delPreOrderAVG(ids:String) = """ 
                delete ZB_PRE_ORDER_AVG  where PREORD_AVG_ID in 
                
      (
                  """+ids+""")"""
                  
  
  val updateparentRecords="""
    update ZB_PRE_ORDER set 
                            DEL_DAY_CALC_TYPE  =?
                          , STORE_SALES_FROM      = trunc(?)
                          , STORE_SALES_TO       = trunc(?)
                          , STORE_CAPTURE_FROM      = trunc(?)  
                          , STORE_CAPTURE_TO = trunc(?)
                          , COT =?
                          , STORE_DELDAYS =? 
                          , DC_DELDAYS =?
            where  1          = 1 
            and  PREORD_ID      = ? """
  
  
  val updateStatus="""
    
    update ZB_PRE_ORDER set 
                         STATUS=?
                          ,AEND_PERS_NR =?
,LETZ_AEND_DAT=?
                          
            where  1          = 1 
            and  PREORD_ID      = ? 
    """
  
  
  val updateStoreList4Qry="""
    
    update zb_pre_order_avg set 
                         store_list=?
                          ,AEND_PERS_NR =?
,LETZ_AEND_DAT=?
                          
            where  1          = 1 
            and  PREORD_AVG_ID      = ? 
            and store_grp_id=?
    
    """
  
  val updateArticleRecords="""
    update zb_pre_order_avg set SPECIAL_PRICE =?
,BUYING_PRICE =?
,TARGET_QTY =?
,COMMENTS =?
,PREFERRED_LIEF_NR=?
,AEND_PERS_NR =?
,LETZ_AEND_DAT=?
,MAX_LIMIT=?
 where  1          = 1 
 and PREORD_AVG_ID =?
    """
  
    
    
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
      AND sperr.sperr_stat   <=2
      AND sperr.art_nr  =?
      AND sperr.var =?
      AND sperr.gebi_nr =?
    """
    result
  } //end of getArtDCSuppQryHead
  
  
     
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
  def getSuppFilterClauss = """ AND  trunc(?)  BETWEEN trunc(liallg.gueltig_ab) AND trunc(liallg.gueltig_bis)
                and to_number(lief.LIEF_NR) = ?
                AND  trunc(?)  BETWEEN trunc(sperr.gueltig_ab) AND trunc(sperr.gueltig_bis)""""
    
  def getTempAVGSuppQryWhereClause(suppNo: Int) = {
    if (suppNo != 0) "  and to_number(ma.LIEF_NR) in (" + suppNo + ") " else ""
  }
    
  def getArtSuppSerchQry(delDayFrom:Date,suppNo: Int,supName:String) = {
    var qry = if (suppNo != 0) getArtSuppQryHeadWhereClause(suppNo) else getArtSuppNameQryHeadWhereClause(supName)
    qry += " AND ( (\'" + DateUtil.getQueryDate(delDayFrom) + "\')  BETWEEN trunc(liallg.gueltig_ab) AND trunc(liallg.gueltig_bis)) " 
    qry + getArtSuppQryGroupClause
    
  } // end getArtSuppSerchQry 

  def getArtSuppNameQryHeadWhereClause(supName:String) = { " and li.match_name LIKE '" + supName.trim() + "'" }
  
  def getArtSuppQryGroupClause = { " GROUP By li.lief_nr ,li.match_name,lief.art_nr ,lief.var ,lief.gebi_nr " }
  
def getArtSuppQryHeadWhereClause(suppNo: Int) = { " and to_number(lief.LIEF_NR) in (" + suppNo + ") " }


val insertFixedDeliveryDays= """ 
      insert into zb_pre_order_avg_deldays (
      PREORD_DD_ID
      ,PREORD_AVG_ID
      ,SALES_DELDAY
      ,STORE_DELDAY
      ,ERST_PERS_NR
      ,ERST_DAT
      ,AEND_PERS_NR
      ,LETZ_AEND_DAT
      )
                                      values(
                                         ZB_PRE_ORDER_AVG_DD_SEQ.nextval
                                        , ?
                                         ,?
                                         ,?
                                         ,?
                                         ,?
                                         ,?
                                         ,?)
                                         """

  
 /* qyery to Load Store and DC deliver days  */  
  val loadFixedDeliveryDays=""" 
                select po.preord_id, pa.preord_avg_id,po.store_sales_from,po.store_sales_to, po.store_deldays,po.dc_deldays,pa.store_grp_id 
                from zb_pre_order po, zb_pre_order_avg pa
                where 1 = 1
                and po.del_day_calc_type = 'FIXED'
                and po.preord_id=pa.preord_id
                and po.preord_id in (?) """
  
  /* qyery to publish Store and DC deliver days  */
  val insertFixedDeliveryDays4FixedQuery= """ 
      insert into zb_pre_order_avg_deldays 
                                      values(
                                         ZB_PRE_ORDER_AVG_DD_SEQ.nextval,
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
                                         ,?)"""
  
  
  
  val getSTGInfoQry4Pre = """
  SELECT g.eksg_xd_id,g.projekt_xd_id,g.group_id, g.group_name, gd.group_details_id, gd.hier_lfd 
  FROM zb_price_group g, zb_price_group_details gd 
  WHERE g.group_id = gd.group_id(+)
    """ 
  val qryTogetMoqFactor =""" select  distinct miab_menge AS MOQ,VIELF_KZ AS MOQ_FACTOR
                from ma_hier_var_ek_gebi_lief_dt mhve
                where 1               = 1      
                  and   trunc(sysdate) between mhve.gueltig_ab and  mhve.gueltig_bis 
                  and   (   mhve.hier_lfd =0 OR  
                                mhve.hier_lfd IN (SELECT hier_lfd FROM zb_vl WHERE  kz_aktiv =1  ) 
                        ) 
and art_nr= ?
AND VAR=?
AND GEBI_NR=? """
 
  val qryForgetTargetQtyMaxCheck = """ select  poa.target_qty AS Target , poa.max_limit  AS maxcheck
  from zb_pre_order po, 
       zb_pre_order_avg poa    
where 1 = 1 
   and po.preord_id = poa.preord_id
   and po.eksg_xd_id = ?
   and poa.art_nr= ?
   and poa.var=?
   and poa.ek_gebi_nr= ?
   and po.preord_id = ?
   """
  
}