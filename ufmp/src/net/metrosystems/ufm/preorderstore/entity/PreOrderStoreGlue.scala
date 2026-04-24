package net.metrosystems.ufm.preorderstore.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet
import java.util.Date
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.DateUtil
import java.sql.Connection
import java.sql.CallableStatement
import java.sql.SQLException
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.masterdata.ArtDCStoreTreeEntity
import java.util.Calendar
import java.sql.PreparedStatement
import net.metrosystems.ufm.preorderstore.PreOrderStoreScreen
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import java.text.SimpleDateFormat
import java.time.{Instant, LocalDate, ZoneId}
import java.time.temporal.ChronoUnit

@serializable
class PreOrderStoreGlue(mainScreen: PreOrderStoreScreen) extends DBGlue[PreOrderStoreFlatEntity] {

  val parametres = mainScreen.selFLEnty

  def defaultMapping = (rs: ResultSet) => {
    val enty = PreOrderStoreFlatEntity(rs.getInt("salespreordId"),
      rs.getInt("PreordAvgId"),
      rs.getInt("PreordDdId"),
      rs.getInt("PreordStoreId"),
      DateUtil.toUtilDate(rs.getDate("SalesFrom")),
      DateUtil.toUtilDate(rs.getDate("SalesTo")),
      DateUtil.toUtilDate(rs.getDate("CapFrom")),
      DateUtil.toUtilDate(rs.getDate("CapTo")),
      rs.getString("Cot"),
      rs.getInt("CurrWeek"),
      rs.getInt("dcNr"),
      rs.getInt("hier_lfd"),
      rs.getInt("projid"),
      rs.getInt("ArtNr"),
      rs.getInt("Var"),
      rs.getInt("Gebi"),
      rs.getFloat("ordQty"),
      DateUtil.toUtilDate(rs.getDate("Delday")),
      DateUtil.toUtilDate(rs.getDate("Salesday")),
      rs.getFloat("specialpr"),
      rs.getFloat("buyingpr"),
      rs.getString("comments"))
    enty.setDescription_=(rs.getString("Description"))
    enty.setStores_=(rs.getString("Stores"))
    enty.setProjType_=(rs.getInt("projtype"))
    enty
  }

  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

  lazy val stMDMap = RootApp.proxyMD.getStoreInfoMap().values.map { st => (st.stNr, st.stHierLfd) } toMap
  lazy val eksgId = getEksgId(parametres.puar)

  lazy val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap()
  lazy val storeHierLfdMap = RootApp.proxyMD.getStoreInfoMap().map(ele => (ele._2.stHierLfd, ele._2.stNr))

  lazy val artMd = RootApp.proxyMD.getArticleInfoMap()

  val filterCriteria = (ele: ArtDCStoreTreeEntity) => { (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2) }

  lazy val mdResult = artDcStInfoMap.filter(ele => filterCriteria(ele))

  /**
   * To get select filter details
   */
  def getDescriptionAndCapturingPeriod(preOrderStoreFilterEnty: PreOrderStoreFilterEntity, eksgID: Int, hier_lfd: Int, isFromPuarAndSid: Boolean = false): ListBuffer[PreOrderStoreCapturingEntity] = {
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    val listBuffer = new ListBuffer[PreOrderStoreCapturingEntity]()
    try {
      val query = isFromPuarAndSid match {
        case true  => capturingPeriodAndDescriptionQry
        case false => capturingPeriodAndDescriptionQry + preOrderStoreFilterEnty.getWhereClause()
      }
      log.info("Select filter criteria query:" + query)
      pstmt = con.prepareStatement(query)
      pstmt.setInt(1, eksgID)
      pstmt.setInt(2, hier_lfd)
      rs = pstmt.executeQuery()
      while (rs.next()) {
        listBuffer.append(PreOrderStoreCapturingEntity(DateUtil.toUtilDate(rs.getDate("SalesFrom")),
          DateUtil.toUtilDate(rs.getDate("SalesTo")),
          DateUtil.toUtilDate(rs.getDate("SalesCapFrom")),
          DateUtil.toUtilDate(rs.getDate("SalesCapTo")),
          rs.getString("SalesDesc"),
          rs.getInt("Store"),
          rs.getString("Status")))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getDescriptionAndCapturingPeriod() operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getDescriptionAndCapturingPeriod() operation is failed ")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    listBuffer
  } // end of getDescriptionAndCapturingPeriod

  /**
   * To get a complete data about a single definition
   */
  def getPreOrderArtList(filterEnty: PreOrderStoreFilterEntity, defEnty: PreOrderStoreDefinitionEntity = null, isFromArtRefresh: Boolean = false): ListBuffer[PreOrderStoreDefinitionEntity] = {
    val con = RootApp.datasource.getConnection
    var defList: ListBuffer[PreOrderStoreDefinitionEntity] = ListBuffer[PreOrderStoreDefinitionEntity]()
    try {
      val (qry, params) = (isFromArtRefresh && defEnty != null) match {
        case true  => 
          val desc = (if(defEnty.description !=null && !defEnty.description.isEmpty()) defEnty.description.replace("'","") else "") 
        ((artQry + whereCondition), eksgId :: stMDMap(filterEnty.sid.split("-")(0).trim().toInt) :: defEnty.capturePeriodFrom :: defEnty.capturePeriodTo :: defEnty.salesPeriodFrom :: defEnty.salesPeriodTo :: desc :: Nil)
        case false => ((artQry + filterEnty.getWhereClause()), eksgId :: stMDMap(filterEnty.sid.split("-")(0).trim().toInt) :: Nil)
      }
      val artList = getArtList(qry, params)
      log.info("Start of Definition.." + System.currentTimeMillis())
      defList = getDefinitionEnty(artList, params, con).filter(_.artList.size > 0)
      log.info("End of Definition.." + System.currentTimeMillis())

      if (defList != null && defList.size > 0) {
        defList.foreach(defEnty => {
          if (defEnty != null && defEnty.artList.size > 0) {
            /** To set the Article Description to the articles list */
            log.info("Start of setArticleInfo ..." + System.currentTimeMillis())
            setArticleInfo(defEnty.artList, artMd, con)
            log.info("End of setArticleInfo ..." + System.currentTimeMillis())

            /** To set the packaging Type to the articles list */
            log.info("Start of setPackageType ..." + System.currentTimeMillis())
            setPackageType(defEnty.artList, con)
            log.info("End of setPackageType ..." + System.currentTimeMillis())

            /** To set the MOQ & Factor to the articles list */
            log.info("Start of MOQ & Factor...." + System.currentTimeMillis())
            setMOQAndFactor(defEnty.artList, con)
            log.info("End of MOQ & Factor list.." + System.currentTimeMillis())

            /** To set the BdlInfo to the articles list */
            log.info("Start of BdlInfo...." + System.currentTimeMillis())
            setBdlInfo(defEnty.artList, con)
            log.info("End of BdlInfo...." + System.currentTimeMillis())
            
            /** To set the Eligibility for order of the articles list */
            log.info("Start of Eligibility for order...." + System.currentTimeMillis())
            mainScreen.setStatusAndEligibility(defEnty)
            log.info("End of Eligibility for order...." + System.currentTimeMillis())
          }
        })
      }

    } catch {
      case e: Exception => log.error("getPreOrderArtList() call failed", e)
    } finally {
      if (con != null) con.close()
    }
    defList
  } // end of getPreOrderArtList

  /**
   * To get falt entity deatils
   */
  def getArtList(query: String, parameters: List[Any]): ListBuffer[PreOrderStoreFlatEntity] = {
    var artList = ListBuffer[PreOrderStoreFlatEntity]()
    try {
      log.info("To get articles query " + query)
      log.info("To get articles query start:" + System.currentTimeMillis())
      artList ++= _load(query, parameters)
      log.info("To get articles query end:" + System.currentTimeMillis())
    } catch {
      case e: Exception => log.error("getArtList() failed ", e)
    }
    artList
  } // end of getArtList

  /**
   * Transform the falt entity into hierarchy
   * Defintition under that articles under that sales & deliver details
   * under that store info
   */
  def getDefinitionEnty(flatEntyList: ListBuffer[PreOrderStoreFlatEntity], param: List[Any], con: Connection): ListBuffer[PreOrderStoreDefinitionEntity] = {
    var defEnty: ListBuffer[PreOrderStoreDefinitionEntity] = ListBuffer[PreOrderStoreDefinitionEntity]()
    try {
      val definitionEnty = (flatEnty: PreOrderStoreFlatEntity) => {
        PreOrderStoreDefinitionEntity(flatEnty.salesPeriodId,
          flatEnty.salesPeriodFrom,
          flatEnty.salesPeriodTo,
          flatEnty.capturePeriodFrom,
          flatEnty.capturePeriodTo,
          flatEnty.cot,
          flatEnty.currentWeek,
          flatEnty.getDescription)
      }
      val artEnty = (flatEnty: PreOrderStoreFlatEntity) => {
        val TargetQty = getTargetQtyMaxCheck(parametres.puar,flatEnty.artNr,flatEnty.varNr, flatEnty.gebiNr,flatEnty.salesPeriodId, flatEnty.delDay)
        val storeQty = getQuantitiesPreOrd(parametres.puar,flatEnty.artNr,flatEnty.varNr, flatEnty.gebiNr,flatEnty.salesPeriodId, flatEnty.delDay)
        var target = 0f
        TargetQty.foreach(ele=>{target = ele._1})
        val remLimit = target - storeQty
        val articleENty = PreOrderStoreArtikelEntity(flatEnty.salesPeriodId,
          flatEnty.artId,
          flatEnty.artNr,
          flatEnty.varNr,
          flatEnty.gebiNr,
          flatEnty.projectId,
          flatEnty.specialPr,
          flatEnty.buyingPr,
          remLimit,
          flatEnty.comment)
        articleENty.avg = ArtVarGeb(flatEnty.artNr, flatEnty.varNr, flatEnty.gebiNr)
        articleENty.setProjType_=(flatEnty.getProjType)
        (flatEnty.getStores != null && !flatEnty.getStores.isEmpty()) match {
          case true  => articleENty.hierLfdList.++=(flatEnty.getStores.split(",").toList)
          case false => // Nothing
        }
        articleENty
      }

      val delDayEnty = (flatEnty: PreOrderStoreFlatEntity) => {
      val deliveryDayEnty =  PreOrderStoreDelDayEntity(ArtVarGeb(flatEnty.artNr, flatEnty.varNr, flatEnty.gebiNr),
          flatEnty.artId,
          flatEnty.delDayId,
          flatEnty.salesDay,
          flatEnty.delDay,
          flatEnty.storeQty)
          deliveryDayEnty.setProjType_=(flatEnty.getProjType)
          deliveryDayEnty
      }

      val storeEnty = (dc: Int, delDayEnty: PreOrderStoreDelDayEntity, flatEnty: PreOrderStoreFlatEntity) => {
        val (sid, hierLfd) = (flatEnty.hier_lfd != 0) match {
          case true => storeHierLfdMap.isDefinedAt(flatEnty.hier_lfd) match {
            case true  => (storeHierLfdMap.get(flatEnty.hier_lfd).get.toString, flatEnty.hier_lfd)
            case false => ("0", 0)
          }
          case false => {
            val hierLfd = stMDMap.isDefinedAt(parametres.sid.split("-")(0).trim().toInt) match {
              case true  => stMDMap.get(parametres.sid.split("-")(0).trim().toInt).get
              case false => 0
            }
            (parametres.sid.split("-")(0).trim(), hierLfd)
          }
        }
        delDayEnty.storeList.++=(ListBuffer(PreOrderStoreInfoEntity(delDayEnty.avg,
          delDayEnty.delDayId,
          flatEnty.storeId,
          sid,
          hierLfd,
          flatEnty.storeQty,
          dc)))
      }

      def storeFun = (delDayEnty: PreOrderStoreDelDayEntity, storeList: ListBuffer[PreOrderStoreFlatEntity]) => {
        val hierLid = stMDMap.isDefinedAt(parametres.sid.split("-")(0).trim().toInt) match {
          case true  => stMDMap.get(parametres.sid.split("-")(0).trim().toInt).get
          case false => 0
        }
        delDayEnty.getProjType match {
          case 4 => {
            val supplierNr = getSupplier(delDayEnty.avg.artNo, delDayEnty.avg.varNo, delDayEnty.avg.gebNo, hierLid, con)
            if(supplierNr !=0)storeEnty(supplierNr, delDayEnty, storeList.head)
          }
          case _ => {
            mdResult.filter(ele => ele.avg == delDayEnty.avg && ele.hierLfd == hierLid && ele.bkCode <= 2)
              .groupBy(ele => (ele.avg, ele.hierLfd)).values
              .map(_.head.dcId).map(ele => storeEnty(ele, delDayEnty, storeList.head))
          }
        }
        
        delDayEnty
      }

      def delDayFun = (articleEnty: PreOrderStoreArtikelEntity, delDayList: ListBuffer[PreOrderStoreFlatEntity]) => {
        delDayList.groupBy(delDayEnty).map(ele => {
          val enty = storeFun(ele._1, ele._2)
          if (enty.storeList.size > 0) articleEnty.delDaysList.+=(enty)
        })
        articleEnty
      }

      def articleFun = (definitionEnty: PreOrderStoreDefinitionEntity, artEntyList: ListBuffer[PreOrderStoreFlatEntity]) => {
        artEntyList.groupBy(artEnty).map(ele => {
          val enty = delDayFun(ele._1, ele._2)
          if ((enty.hierLfdList.isEmpty || enty.hierLfdList.contains(param(1).toString)) && enty.delDaysList.size > 0) definitionEnty.artList.+=(enty)
        })
        definitionEnty
      }

      def definitionFun = (flatEntyList: ListBuffer[PreOrderStoreFlatEntity]) => {
        flatEntyList.groupBy(definitionEnty).map(ele => {
          val enty = articleFun(ele._1, ele._2)
          defEnty += enty
        })
      }

      definitionFun(flatEntyList)

    } catch {
      case sqlEx: SQLException => log.error("getDefinitionEnty() failed ", sqlEx)
      case ex: Exception       => log.error("getDefinitionEnty() failed ", ex)
    }
    defEnty
  } // end of getDefinitionEnty

  /**
   * To save the store qty deatils
   */
  def saveQtyInfo(delDayEntyList: ListBuffer[PreOrderStoreDelDayEntity]): Int = {
    val con = RootApp.datasource.getConnection
    var result = 0
    try {
      val addStoreList = delDayEntyList.flatMap(_.storeList).filter(_.storeId == 0)
      val updateStoreList = delDayEntyList.flatMap(_.storeList).filter(_.storeId != 0)
      if (addStoreList.size > 0) {
        insertStoreRecord(addStoreList, con)
        result = 1
      }
      if (updateStoreList.size > 0) {
        updateStoreRecord(updateStoreList, con)
        result = 1
      }

    } catch {
      case sql: SQLException =>
        log.error(" error occured in savePriceInfo() details", sql); throw sql
      case e: Exception => log.error(" error occured in savePriceInfo() details", e); throw e
    } finally {
      if (con != null) con.close()
    }
    result
  } // end of saveQtyInfo

  /**
   * insert store qty deatils
   */
  def insertStoreRecord(storeList: ListBuffer[PreOrderStoreInfoEntity], con: Connection) = {
    var prstmt: PreparedStatement = null
    try {
      prstmt = con.prepareStatement(insertStoreRecordQry)
      storeList.foreach(eleSt => {
        prstmt.setLong(1, eleSt.delDayId)
        prstmt.setInt(2, eleSt.hierLfd)
        prstmt.setFloat(3, eleSt.getStoreQty)
        prstmt.setInt(4, eleSt.dc)
        prstmt.setString(5, parametres.getUserId)
        prstmt.setString(6, parametres.getUserId)
        prstmt.addBatch()
      })
      prstmt.executeBatch()
    } catch {
      case sql: SQLException =>
        log.error(" error while inserting DC record", sql); throw sql
      case e: Exception => log.error(" error while inserting DC record", e); throw e
    } finally {
      if (prstmt != null) prstmt.close()
    }
  } // end of insertStoreRecord

  /**
   * update store qty deatils
   */
  def updateStoreRecord(storeList: ListBuffer[PreOrderStoreInfoEntity], con: Connection) = {
    var prstmt: PreparedStatement = null
    try {
      prstmt = con.prepareStatement(updateStoreRecordQry)
      storeList.foreach(eleSt => {
        prstmt.setFloat(1, eleSt.getStoreQty)
        prstmt.setLong(2, eleSt.storeId)
        prstmt.setLong(3, eleSt.delDayId)
        prstmt.addBatch()
      })
      prstmt.executeBatch()
    } catch {
      case sql: SQLException =>
        log.error(" error while inserting DC record", sql); throw sql
      case e: Exception => log.error(" error while inserting DC record", e); throw e
    } finally {
      if (prstmt != null) prstmt.close()
    }
  } // updateStoreRecord

   def getQuantitiesPreOrd(eksg:Int,artNr:Int,varNr:Int,gebiNr:Int,Pid:Long,deldate:Date):Float ={
   
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var sum=0f
    val currentDate = new Date()
    def convertToLocalDate(date: Date): LocalDate = {
      date.toInstant.atZone(ZoneId.systemDefault()).toLocalDate()
   }
    val localDate1 = convertToLocalDate(currentDate)
    val localDate2 = convertToLocalDate(deldate)
    val days = ChronoUnit.DAYS.between(localDate1, localDate2)
    val eksg_xd_id = getEKSGXDID(con,eksg)
    
    try {
      
      pStmt = con.prepareStatement(qryForGettinggetQuantitiesPreOrder/*(days.toInt)*/)
      log.info("qryForGettinggetQuantitiesPreOrder :" + qryForGettinggetQuantitiesPreOrder(days.toInt))
      pStmt.setInt(1,eksg_xd_id)
      pStmt.setInt(2,artNr)
      pStmt.setInt(3,varNr)
      pStmt.setInt(4,gebiNr)
      pStmt.setLong(5,Pid)
      val rs = pStmt.executeQuery()
      while (rs.next()) { 
        val summ = rs.getFloat("TotalSollmenge")
          sum = summ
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
    sum

  }
  
   def getQuantitiesPreOrdDelday(eksg:Int,artNr:Int,varNr:Int,gebiNr:Int,Pid:Long,deldate:Date):Float ={
   
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var sum=0f
    val currentDate = new Date()
    def convertToLocalDate(date: Date): LocalDate = {
      date.toInstant.atZone(ZoneId.systemDefault()).toLocalDate()
   }
    val localDate1 = convertToLocalDate(currentDate)
    val localDate2 = convertToLocalDate(deldate)
    val days = ChronoUnit.DAYS.between(localDate1, localDate2)
    val eksg_xd_id = getEKSGXDID(con,eksg)
    
    try {
      
      pStmt = con.prepareStatement(qryForGettinggetQuantitiesPreOrderDelday(days.toInt))
      log.info("qryForGettinggetQuantitiesPreOrder :" + qryForGettinggetQuantitiesPreOrderDelday(days.toInt))
      pStmt.setInt(1,eksg_xd_id)
      pStmt.setInt(2,artNr)
      pStmt.setInt(3,varNr)
      pStmt.setInt(4,gebiNr)
      pStmt.setLong(5,Pid)
      val rs = pStmt.executeQuery()
      while (rs.next()) { 
        val summ = rs.getFloat("TotalSollmenge")
          sum = summ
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
    sum

  }
   
    def getQuantitiesPreOrdDeldayStore(eksg:Int,artNr:Int,varNr:Int,gebiNr:Int,Pid:Long,deldate:Date):Float ={
   
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var sum=0f
    val currentDate = new Date()
    def convertToLocalDate(date: Date): LocalDate = {
      date.toInstant.atZone(ZoneId.systemDefault()).toLocalDate()
   }
    val localDate1 = convertToLocalDate(currentDate)
    val localDate2 = convertToLocalDate(deldate)
    val days = ChronoUnit.DAYS.between(localDate1, localDate2)
    val eksg_xd_id = getEKSGXDID(con,eksg)
    val hierLfd = getHierLfd(parametres)
    
    try {
      
      pStmt = con.prepareStatement(qryForGettinggetQuantitiesPreOrderDeldayStore(days.toInt))
      log.info("qryForGettinggetQuantitiesPreOrder :" + qryForGettinggetQuantitiesPreOrderDeldayStore(days.toInt))
      pStmt.setInt(1,eksg_xd_id)
      pStmt.setInt(2,artNr)
      pStmt.setInt(3,varNr)
      pStmt.setInt(4,gebiNr)
      pStmt.setLong(5,Pid)
      pStmt.setInt(6,hierLfd)
      val rs = pStmt.executeQuery()
      while (rs.next()) { 
        val summ = rs.getFloat("TotalSollmenge")
          sum = summ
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
    sum

  }
  
  def getQuantitiesPreOrdStore(eksg:Int,artNr:Int,varNr:Int,gebiNr:Int,Pid:Long,deldate:Date):Float ={
   
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var sum=0f
    val currentDate = new Date()
    def convertToLocalDate(date: Date): LocalDate = {
      date.toInstant.atZone(ZoneId.systemDefault()).toLocalDate()
   }
    val localDate1 = convertToLocalDate(currentDate)
    val localDate2 = convertToLocalDate(deldate)
    val days = ChronoUnit.DAYS.between(localDate1, localDate2)
    val eksg_xd_id = getEKSGXDID(con,eksg)
    //val hier_lfd = getHierlfdd(con,sid)
    val hierLfd = getHierLfd(parametres)
    
    try {
      
      pStmt = con.prepareStatement(qryForGettinggetQuantitiesPreOrderStore/*(days.toInt)*/)
      log.info("qryForGettinggetQuantitiesPreOrder :" + qryForGettinggetQuantitiesPreOrderStore(days.toInt))
      pStmt.setInt(1,eksg_xd_id)
      pStmt.setInt(2,artNr)
      pStmt.setInt(3,varNr)
      pStmt.setInt(4,gebiNr)
      pStmt.setLong(5,Pid)
      pStmt.setInt(6,hierLfd)
      val rs = pStmt.executeQuery()
      while (rs.next()) { 
        val summ = rs.getFloat("TotalSollmenge")
          sum = summ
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
    sum

  }
  
  def getTargetQtyMaxCheck(eksg:Int,artNr:Int,varNr:Int,gebiNr:Int,Pid:Long,deldate:Date):HashMap[Float,Int] ={
   
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var sum=0f
    var TargetMax = HashMap[Float,Int]()
    val currentDate = new Date()
    def convertToLocalDate(date: Date): LocalDate = {
      date.toInstant.atZone(ZoneId.systemDefault()).toLocalDate()
   }
    val localDate1 = convertToLocalDate(currentDate)
    val localDate2 = convertToLocalDate(deldate)
    val days = ChronoUnit.DAYS.between(localDate1, localDate2)
    val eksg_xd_id = getEKSGXDID(con,eksg)
    
    try {
      
      pStmt = con.prepareStatement(qryForgetTargetQtyMaxCheck/*(days.toInt)*/)
      log.info("qryForGettinggetQuantitiesPreOrder :" + qryForgetTargetQtyMaxCheck(days.toInt))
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
  
  def getHierlfdd(con: Connection,sid:Int):Int=
 {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var hier_lfdd=0
    try {
      pStmt = con.prepareStatement(qryforHierlfd)
      log.info("qryforHierlfd :" + qryforHierlfd)
      pStmt.setInt(1,sid)
      rs = pStmt.executeQuery()
      
      while (rs.next()) {
             
                 hier_lfdd = rs.getInt("HIER_LFD")
   
             }
       } catch {
      case sqlE: SQLException =>{      
        log.info("  SQL EXCEPTION IN getHierlfdd:", sqlE)     
      }  
      case e: Exception => {
              log.info("EXCEPTION IN getHierlfdd:", e)
           }
          } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
          
    hier_lfdd
 } 
  
  /**
   * To get user select filter info
   */
  def getParameters(filterEnty: PreOrderStoreFilterEntity): List[Any] = {
    var parameters = List[Any]()
    try {
      parameters = eksgId :: stMDMap(filterEnty.sid.split("-")(0).trim().toInt) :: parameters
    } catch {
      case e: Exception => log.error("getParameters() failed.", e); throw e
    }
    parameters
  } // end of getParameters

  /**
   * To get Hierlfd number
   */
  def getHierLfd(filterEnty: PreOrderStoreFilterEntity): Int = {
    var hierLfd: Int = 0
    try {
      hierLfd = stMDMap.getOrElse(filterEnty.sid.split("-")(0).trim().toInt, 0)
    } catch {
      case e: Exception => {
        log.error("getHierLfd() failed:", e)
        //throw e
      }
    }
    hierLfd
  }

  /**
   * To get Dc number
   */
  def getDcNr(artNr: Int, varNr: Int, gebi: Int, hierLfd: Int): Int = {
    val result = mdResult.filter(ele => ele.avg.artNo == artNr && ele.avg.varNo == varNr && ele.avg.gebNo == gebi && ele.hierLfd == hierLfd)
    val dcNr = result.isEmpty match {
      case true  => 0
      case false => result.head.dcId
    }
    dcNr
  } // end of getDcNr

  /** set the article information like article desc from "In Memory Data" */
  def setArticleInfo(artList: ListBuffer[PreOrderStoreArtikelEntity], artMD: HashMap[ArtVarGeb, ArticleInfoEntity], con: Connection): Unit = {
    var prst: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val articleMd = artMD.values.toList
    val currentDate = new Date()
    artList.foreach(artEle => {
      val ele = articleMd.filter(_.avg == artEle.avg)
      if (!ele.isEmpty) {
        artEle.setArtDesc_=(ele.head.articleDescription)
      } else {
        try {
          prst = con.prepareStatement(artInfoQry.toString())
          prst.setInt(1, artEle.artNr)
          prst.setInt(2, artEle.varNr)
          prst.setInt(3, artEle.gebiNr)
          prst.setDate(4, DateUtil.toSqlDate(currentDate))
          prst.setDate(5, DateUtil.toSqlDate(currentDate))
          prst.setDate(6, DateUtil.toSqlDate(currentDate))
          rs = prst.executeQuery()
          while (rs.next()) {
            val artDesc = rs.getString("artDesc")
            artEle.setArtDesc_=(artDesc)
          } // end of while loop

        } catch {
          case sqlE: SQLException => {
            log.error("setArticleInfo() failed:", sqlE)
            throw sqlE
          }
          case e: Exception => {
            log.error("setArticleInfo() failed:", e)
            throw e
          }
        } finally {
          if (prst != null) prst.close()
          if (rs != null) rs.close()
        } 
      } 
    })
  } // end  setArticleInfo

  /**
   * set MOQ and FACTOR for each  article
   */
  def setMOQAndFactor(lbOrders: ListBuffer[PreOrderStoreArtikelEntity], con: Connection) = {
    val pStmt = con.prepareStatement(artDCMOQFactorQuery)
    val hierLfd = getHierLfd(parametres)
    var rs: java.sql.ResultSet = null
    try {
      log.debug("artDCMOQFactorQuery:" + artDCMOQFactorQuery)
      lbOrders.foreach(ele => {
        val dcNr = getDcNr(ele.artNr, ele.varNr, ele.gebiNr, hierLfd)
        /** set the input values */
        pStmt.setInt(1, ele.artNr)
        pStmt.setInt(2, ele.varNr)
        pStmt.setInt(3, ele.gebiNr)
        pStmt.setInt(4, dcNr)
        rs = pStmt.executeQuery()
        var moq = 1f; var dcFactor = false;
        if (rs.next()) {
          moq = rs.getFloat("moq")
          dcFactor = if (rs.getInt("isMultiple") == 0) false else true
        } //end of while  
        ele.setMOQ_=(moq)
        ele.setMOQFactor_=(dcFactor)
      }) // end of order loop
    } catch {
      case sqlE: SQLException => {
        log.error("setMOQAndFactor()  failed:", sqlE)
        //throw sqlE
      }
      case e: Exception => {
        log.error("setMOQAndFactor()  failed:", e)
        //throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
  } // end of setSuppMOQAndFactor

  /**
   * To set Package Type
   */
  def setPackageType(artList: ListBuffer[PreOrderStoreArtikelEntity], con: Connection): Unit = {
    val articlesMap = artList.groupBy(_.avg)
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(packageTypeQry)
      articlesMap.foreach(eleArt => {
        val pt = getPT(eleArt._1.artNo, eleArt._1.gebNo, con, pStmt)
        eleArt._2.head.setPT_=(pt)
      })
    } catch {
      case sqlE: SQLException => {
        log.error("setPackageType() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setPackageType() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    }
  } // end of setPackageType

  /**
   * To get Package Type
   */
  def getPT(artNr: Int, gebiNr: Int, con: Connection, pStmt: PreparedStatement): String = {
    var pt = ""
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setDate(1, DateUtil.getCurrentDate())
      pStmt.setInt(2, artNr)
      pStmt.setInt(3, gebiNr)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        pt = rs.getString("pt")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getPT() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    pt
  } //end of getPT

  /**
   * set the  buyingBdlQty ,salesBdl and buyingBdl
   */
  def setBdlInfo(artList: ListBuffer[PreOrderStoreArtikelEntity], con: Connection) = {
    val pStmt = con.prepareStatement(artBdlInfoQry.toString())
    try {
      log.debug(" artBdlInfoQry.toString():" + artBdlInfoQry.toString())

      artList.foreach(eleArt => {
        val bundleQty = getBdlInfo(eleArt.artNr, eleArt.gebiNr, con, pStmt)
        eleArt.setBuyingBdlQty_=(bundleQty)
      }) // end of article
    } catch {
      case sqlE: SQLException => {
        log.error("setBdlInfo() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setBdlInfo() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } // end of setBdlInfo  

  /**
   * To get buyingBdlQty ,salesBdl and buyingBdl
   */
  def getBdlInfo(artNr: Int, gebiNr: Int, con: Connection, pStmt: PreparedStatement): Float = {
    var rs: java.sql.ResultSet = null
    var buyingBdlQty = 0f
    try {
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, gebiNr)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        buyingBdlQty = rs.getFloat("buyingBdlQty")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getBdlInfo() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    buyingBdlQty
  } //end of getBdlInfo   

  
  /**
   * Get Supplier for AssortType 4
   * Simple DSD Articles.
   * */
  def getSupplier(artNr: Int, varNr: Int, gebiNr: Int, hier_lfd: Int, con: Connection): Int = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var supplierNr: Int = 0
    try {
      pStmt = con.prepareStatement(mdQueryForAssortTypeFour)
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, varNr)
      pStmt.setInt(3, gebiNr)
      pStmt.setInt(4, hier_lfd)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        supplierNr = rs.getInt("LIEF_NR")
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getSupplier() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("getSupplier() operation is failed:", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    supplierNr
  }

  /**Get EksgId by using puar */
  def getEksgId(puar: Int): Int = {
    val con = RootApp.datasource.getConnection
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
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close
    } //end of finally
    eksgId
  } //end of getEksgId

  /*************************SQL Queries*************************************************/

  /*
   * Query to get select filter details
   */
  val capturingPeriodAndDescriptionQry = """
select distinct po.store_sales_from SalesFrom,
       po.store_sales_to SalesTo, 
       po.store_capture_from SalesCapFrom, 
       po.store_capture_to SalesCapTo, 
       pos.hier_lfd Store,
       po.sales_desc SalesDesc, 
       po.status Status
  from zb_pre_order po, 
       zb_pre_order_avg poa, 
       zb_pre_order_avg_deldays pod, 
       zb_pre_order_avg_dd_stores pos
where 1 = 1 
   and po.preord_id = poa.preord_id
   and poa.preord_avg_id = pod.preord_avg_id
   and pod.preord_dd_id = pos.preord_dd_id(+)
   and po.status = 'PUB'
   and po.eksg_xd_id = ?
   and pos.hier_lfd(+) = ?
  """
  /*
   * Query to get Atricles
   */

  val artQry = """

select po.preord_id salespreordId, 
       poa.preord_avg_id PreordAvgId,
       pod.preord_dd_id PreordDdId,
       pos.preord_store_id PreordStoreId, 
       po.store_sales_from SalesFrom,
       po.store_sales_to SalesTo,
       po.store_capture_from CapFrom,
       po.store_capture_to CapTo,
       po.cot Cot,
       po.curr_week CurrWeek,
       po.sales_desc Description,
       pos.lager_lief_nr dcNr,
       pos.hier_lfd hier_lfd,
       poa.projekt_xd_id projid, 
       poa.art_nr ArtNr, 
       poa.var Var,
       poa.ek_gebi_nr Gebi,
       poa.store_list Stores,
       pos.soll_menge ordQty,
       pod.store_delday Delday, 
       pod.sales_delday Salesday,
       poa.special_price specialpr, 
       poa.buying_price buyingpr, 
       poa.comments comments,
       poa.proj_typ projtype
  from zb_pre_order_avg_deldays pod,
       zb_pre_order_avg poa,
       zb_pre_order po,
       zb_pre_order_avg_dd_stores pos
 where 1 = 1 
   and po.preord_id = poa.preord_id
   and poa.preord_avg_id = pod.preord_avg_id
   and pod.preord_dd_id = pos.preord_dd_id(+)
   and po.status = 'PUB'
   and po.eksg_xd_id = ?
   and pos.hier_lfd(+) = ?
  """

  val whereCondition = """
       and trunc(po.store_capture_from) = ?
       and trunc(po.store_capture_to) = ?
       and trunc(po.store_sales_from) = ?
       and trunc(po.store_sales_to) = ?
       AND REPLACE( sales_desc,'''','')  = ?
    """
  /*
   * Query for store qty insert
   */
  val insertStoreRecordQry = """
    insert into zb_pre_order_avg_dd_stores(PREORD_STORE_ID, PREORD_DD_ID, HIER_LFD, SOLL_MENGE, LAGER_LIEF_NR, ERST_PERS_NR, ERST_DAT, AEND_PERS_NR, LETZ_AEND_DAT) 
   values(zb_pre_order_avg_dd_store_seq.nextval,?,?,?,?,?,sysdate,?,sysdate)
  """
  /*
   * Query for store qty update
   */
  val updateStoreRecordQry = """
   update zb_pre_order_avg_dd_stores set soll_menge = ?
where PREORD_STORE_ID = ?
and PREORD_DD_ID = ?
   """

  /**
   * Missing article info from zb_artikel_view table
   */
  val artInfoQry = """
                        select 
            art.art_bez as artDesc 
            --  ,art.sg_nummer  sgNr
            --  ,art.gebi content_bundle 
            --  ,art.sorten_text sorttext
            --      ,art.groessen_text sizetext
            --  ,pa.werbe_info as promotion
            from zb_artikel_view  art , ZB_PROJEKTARTIKEL_XD pa
            where  1=1
            and rownum  = 1 
            and art.art_nr  = ?
            and art.var     = ?
            and art.gebi_nr = ?
              and pa.art_nr = art.art_nr   
                  and pa.var =art.var
                  and pa.gebi_nr=art.gebi_nr
              and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
                  and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
                  and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
            """

  /*
   * Query tO get MOQ and FACTOR for the  article and Supplier
   */
  val artDCMOQFactorQuery = """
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

  /*
  * Query to get the gebiQty,salesBdl and buyingBdl
  */
  val artBdlInfoQry = """
        select 
         gebi as buyingBdlQty
        from ma_gebinde
        where 1 =1 
        and  art_nr = ?
          and gebi_nr = ? 
          """
  /*
  * Query to get Packaging Type
  */
  val packageTypeQry = """
    select UC4_VERP_ART  as pt
       from  MA_GEBI_LOG_DAT
       where 1=1 
       and trunc( ?) between trunc( gueltig_ab) and trunc( gueltig_bis) 
       and art_nr = ?
       and gebi_nr = ?
   """
  
  /**
   * Query for AssortTyep 4 for handling 
   * Simple DSD Articles.
   * */
  val mdQueryForAssortTypeFour = """
    SELECT distinct p.lief_nr LIEF_NR
         FROM zb_ma_nww_aufl_dat ma,
                 ma_nww_hier_var_geb_lief_dt p
        WHERE 1=1
          AND TRUNC(sysdate) BETWEEN ma.gueltig_ab AND ma.gueltig_bis
          AND TRUNC(sysdate) BETWEEN p.gueltig_ab AND p.gueltig_bis
          AND ma.sperr_stat   = 0
          AND ma.aktiv_status = 0
          and ma.art_nr       = p.art_nr
          AND ma.var          = p.var
          AND ma.ek_gebi_nr   = p.gebi_nr
          and P.LIEF_NR       = MA.LIEF_NR
          AND p.hier_lfd    in   (ma.hier_lfd, (SELECT hier_lfd
                                     FROM ZB_VL
                                    WHERE 1              = 1
                                      AND sub_in_hier_lfd IS NULL
                                      and KZ_AKTIV         = 1
                                  ))
          and beschaf_kz    = 5
          and ma.art_nr = ?
          and ma.var = ? 
          and ma.ek_gebi_nr = ?
          and ma.hier_lfd   = ?
          and ma.lief_nr not in (select lief_nr from zb_laeger)
    """
  
  def qryForGettinggetQuantitiesPreOrderDelday(deldate:Int) = """ select pos.soll_menge as TotalSollmenge
  from zb_pre_order po, 
       zb_pre_order_avg poa, 
       zb_pre_order_avg_deldays pod, 
       zb_pre_order_avg_dd_stores pos
where 1 = 1 
   and po.preord_id = poa.preord_id
   and poa.preord_avg_id = pod.preord_avg_id
  and pod.preord_dd_id = pos.preord_dd_id(+)
   and po.eksg_xd_id = ?
   and poa.art_nr= ?
   and poa.var=?
   and poa.ek_gebi_nr= ?
   and po.preord_id = ?
   and pod.store_delday= trunc(sysdate) +  """ + deldate +""" """
   
   def qryForGettinggetQuantitiesPreOrderDeldayStore(deldate:Int) = """ select pos.soll_menge as TotalSollmenge
  from zb_pre_order po, 
       zb_pre_order_avg poa, 
       zb_pre_order_avg_deldays pod, 
       zb_pre_order_avg_dd_stores pos
where 1 = 1 
   and po.preord_id = poa.preord_id
   and poa.preord_avg_id = pod.preord_avg_id
  and pod.preord_dd_id = pos.preord_dd_id(+)
   and po.eksg_xd_id = ?
   and poa.art_nr= ?
   and poa.var=?
   and poa.ek_gebi_nr= ?
   and po.preord_id = ?
   and pos.hier_lfd in (?)
   and pod.store_delday= trunc(sysdate) +  """ + deldate +""" """
   
    val qryForGettinggetQuantitiesPreOrder= """ select sum(pos.soll_menge) AS TotalSollmenge
  from zb_pre_order po, 
       zb_pre_order_avg poa, 
       zb_pre_order_avg_deldays pod, 
       zb_pre_order_avg_dd_stores pos
where 1 = 1 
   and po.preord_id = poa.preord_id
   and poa.preord_avg_id = pod.preord_avg_id
  and pod.preord_dd_id = pos.preord_dd_id(+)
   and po.eksg_xd_id = ?
   and poa.art_nr= ?
   and poa.var=?
   and poa.ek_gebi_nr= ?
   and po.preord_id = ?
    """
   
  /* def qryForGettinggetQuantitiesPreOrderStore(deldate:Int) = """ select pos.soll_menge AS TotalSollmenge
  from zb_pre_order po, 
       zb_pre_order_avg poa, 
       zb_pre_order_avg_deldays pod, 
       zb_pre_order_avg_dd_stores pos
where 1 = 1 
   and po.preord_id = poa.preord_id
   and poa.preord_avg_id = pod.preord_avg_id
  and pod.preord_dd_id = pos.preord_dd_id(+)
   and po.eksg_xd_id = ?
   and poa.art_nr= ?
   and poa.var=?
   and poa.ek_gebi_nr= ?
   and po.preord_id = ?
   and pos.hier_lfd in (?)
   and pod.store_delday= trunc(sysdate) +  """ + deldate +"""  """*/
   
    val qryForGettinggetQuantitiesPreOrderStore = """ select pos.soll_menge AS TotalSollmenge
  from zb_pre_order po, 
       zb_pre_order_avg poa, 
       zb_pre_order_avg_deldays pod, 
       zb_pre_order_avg_dd_stores pos
where 1 = 1 
   and po.preord_id = poa.preord_id
   and poa.preord_avg_id = pod.preord_avg_id
  and pod.preord_dd_id = pos.preord_dd_id(+)
   and po.eksg_xd_id = ?
   and poa.art_nr= ?
   and poa.var=?
   and poa.ek_gebi_nr= ?
   and po.preord_id = ?
   and pos.hier_lfd in (?)
   """
   
   /*def qryForgetTargetQtyMaxCheck(deldate:Int) = """ select  poa.target_qty AS Target , poa.max_limit  AS maxcheck
  from zb_pre_order po, 
       zb_pre_order_avg poa, 
       zb_pre_order_avg_deldays pod, 
       zb_pre_order_avg_dd_stores pos
where 1 = 1 
   and po.preord_id = poa.preord_id
   and poa.preord_avg_id = pod.preord_avg_id
  and pod.preord_dd_id = pos.preord_dd_id(+)
   and po.eksg_xd_id = ?
   and poa.art_nr= ?
   and poa.var=?
   and poa.ek_gebi_nr= ?
   and po.preord_id = ?
   and pod.store_delday= trunc(sysdate) +  """ + deldate +""" """*/
  
   val qryForgetTargetQtyMaxCheck = """ select  poa.target_qty AS Target , poa.max_limit  AS maxcheck
  from zb_pre_order po, 
       zb_pre_order_avg poa, 
       zb_pre_order_avg_deldays pod, 
       zb_pre_order_avg_dd_stores pos
where 1 = 1 
   and po.preord_id = poa.preord_id
   and poa.preord_avg_id = pod.preord_avg_id
  and pod.preord_dd_id = pos.preord_dd_id(+)
   and po.eksg_xd_id = ?
   and poa.art_nr= ?
   and poa.var=?
   and poa.ek_gebi_nr= ?
   and po.preord_id = ?
    """
   
   val qryforHierlfd = """ select hier_lfd from zb_rt_bkz2_view  where  bkz= ? and trunc(sysdate) between gueltig_ab and gueltig_bis """
   
   
   
  
}