package net.metrosystems.ufm.suppliercommunication.entity
import java.sql.{ PreparedStatement, SQLException, Connection, CallableStatement, ResultSet }
import java.math.{ BigDecimal => JBigDecimal, BigInteger => JBigInteger, RoundingMode }
import net.metrosystems.base.web.{ RootApp, RootAppConstants }
import net.metrosystems.ufm.generalparameter.entity.{ OrderReportsEntity, OrderReportsTabGlue }
import scala.collection.mutable.{ HashMap, ListBuffer }
import net.metrosystems.ufm.suppliercommunication.email.{ DocumentHolder, EmailConstants, FWMessage, MailUtility }
import net.metrosystems.ufm.suppliercommunication.entity.common.{ CurrencyEntity, SCCommonUtil }
import java.io.{ FileInputStream, BufferedWriter, IOException, OutputStreamWriter, OutputStream, File, FileOutputStream, ByteArrayInputStream, InputStream, ByteArrayOutputStream }
import java.util.{ Locale, Calendar, Properties, Collections }
import com.jcraft.jsch.{ JSchException, ChannelSftp, SftpException, JSch }
import javax.crypto.{ CipherInputStream, Cipher }
import java.util.Date
import scala.annotation.serializable
import scala.math.BigInt.javaBigInteger2bigInt
import javax.mail.internet.MimeUtility
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.generalparameter.entity.SteeringParamEntity
import net.metrosystems.ufm.common.util.UFMUtils
import akka.actor.RootActorPath
import net.metrosystems.ufm.suppliercommunication.entity.common.FormaterUtil
import java.text.SimpleDateFormat
import java.net.SocketException
import org.apache.commons.net.ftp.{ FTPClient, FTPReply }
import com.jcraft.jsch.UserInfo
import org.apache.wicket.Session
import net.metrosystems.base.web.session.RootSession
import sun.misc.BASE64Decoder
import javax.crypto.spec.SecretKeySpec
import java.security.Key
import net.metrosystems.ufm.suppliercommunication.entity.common.SCComparators
import net.metrosystems.ufm.common.reports.ResourceLoader
import net.metrosystems.ufm.suppliercommunication.email.FWMessage
import net.metrosystems.ufm.supplierassignment.entity.SAExportEntity
import net.metrosystems.ufm.orderimport.entity.OIGenericEntity
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOFlatEntity

@serializable
class SCGlue(filterEnty: SCFilterEntity) extends DBGlue[SCEntity] {

  log.debug("call to Supplier Communication Glue")

  def defaultMapping = (rs: ResultSet) => SCEntity(
    rs.getInt("supNo"),
    rs.getString("supName"),
    rs.getString("supEmail"),
    rs.getString("supFaxCode"),
    rs.getString("supFax"),
    rs.getBoolean("supEdi"),
    rs.getString("addressStreet"),
    rs.getString("houseNumber"),
    rs.getString("postalCode"),
    rs.getString("city"),
    rs.getString("supComment"),
    rs.getString("ordNo"),
    rs.getString("dcNo"))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: SCEntity) = {}
  def update(entity: SCEntity) = {}
  def loadAll = _load("", Nil)

  val BBXDRUSHGlue = getBBXDRUSHGlue
  val DSDGlue = getDSDGlue
  val PreOrdGlue = getPreOrdGlue
  val scEDIGlue = getSCEDIGlue
  val scHelperGlue = getSCHelperGlue

  def getSCEDIGlue = new SCEDIGlue(filterEnty)
  def getBBXDRUSHGlue = new SCBBXDRUSHGlue(filterEnty)
  def getDSDGlue = new SCDSDGlue(filterEnty)
  def getPreOrdGlue = new SCPreOrdGlue(filterEnty)
  def getSCHelperGlue = new SCHelperGlue(filterEnty)
  def getSCVTOGlue = new SCVTOGlue(filterEnty)

  val proLoader = ResourceLoader

  lazy val ediAllow = if (RootApp.isEdiAllow.equalsIgnoreCase("J")) true else false
  lazy val ediDSDAllow = if (RootApp.isEdiDsdAllow.equalsIgnoreCase("J")) true else false

  lazy val emailId4AutoExp=getEmail4AutoExport(filterEnty.puar)
  lazy val senderEmail4AutoExp = getEmailForPuarID
  lazy val senderEmailIdbyUserId = getEmailIDFrmUserID
  
  
  /** Differentiates Parent views while saving Order Comments */

  def doSaveOrderComments(scEntities: ListBuffer[SCEntity]) = {
    log.debug("scEntities : " + scEntities)
    var res = 0
    scEntities.foreach(ele => {
      filterEnty.parentView match {
        case RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW => {
          log.debug("Updating order comments for parent view : " + RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW)
          if (ele.isPaxdSupplier) {
            log.debug("Updating order comments for PAXD supplier.. ")
            val orderNumbers = findOrdNoForSelPAXDSupplier(JBigInteger.valueOf(ele.supNo.toInt))
            res = saveOrderComments(orderNumbers, RootAppConstants.ORDER_TYPE_BBXD_ORDER, ele.comment)
          } else if (ele.ordNo != null) {
            log.debug("Updating order comments for non PAXD supplier.. ")
            res = saveOrderComments(ele.ordNo, RootAppConstants.ORDER_TYPE_BBXD_ORDER, ele.comment)
          }
        }
        case RootAppConstants.ORDER_MAINTENANCE => {
          if (ele.ordNo != null && (filterEnty.ordType.equalsIgnoreCase(RootAppConstants.RUSH_TYP)
            || filterEnty.ordType.equalsIgnoreCase(RootAppConstants.RUSH_TYP_UPDT)
            || filterEnty.ordType.equalsIgnoreCase(RootAppConstants.BBXD_TYP_UPDT)
            || filterEnty.ordType.equalsIgnoreCase(RootAppConstants.STOC_TYP)
            || filterEnty.ordType.equalsIgnoreCase(RootAppConstants.PRE_TYP_UPDT)
            || filterEnty.ordType.equalsIgnoreCase(RootAppConstants.PRED_TYP))) {
            log.debug("Updating order comments for parent view : " + RootAppConstants.ORDER_MAINTENANCE)
            res = saveOrderComments(ele.ordNo, RootAppConstants.ORDER_TYPE_RUSH_ORDER, ele.comment)
          }
        }
        case RootAppConstants.STOCK_ORDER_NEW => {
          if (ele.ordNo != null) {
            log.debug("Updating order comments for parent view : " + RootAppConstants.STOCK_ORDER_NEW)
            res = saveOrderComments(ele.ordNo, RootAppConstants.ORDER_TYPE_PRE_ORDER, ele.comment)
          }
        }
        case RootAppConstants.DSD_ORDER_VIEW => {
          if (ele.ordNo != null) {
            log.debug("Updating order comments for parent view : " + RootAppConstants.DSD_ORDER_VIEW)
            res = saveOrderComments(ele.ordNo, RootAppConstants.ORDER_TYPE_DSD_ORDER, ele.comment)
          }
        }
      }

      res match {
        case 1 => log.info("order comment updated successfully")
        case _ => log.info("failed to update order comment ")
      }

    })
  } //end doSaveOrderComments

  /** Retrieves order number in case of PAXD Supplier */

  def findOrdNoForSelPAXDSupplier(supplierNumber: JBigInteger): String = {
    val sb = new StringBuffer()
    var pStmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {
      val paxdOrdNoQuery = paxdOrdNoHead + filterEnty.getPaxdSupOrdNo() + paxdOrdNoTail
      log.debug(" Query for Order No of PAXD supplier " + paxdOrdNoQuery)
      pStmt = con.prepareStatement(paxdOrdNoQuery)

      pStmt.setDate(1, DateUtil.toSqlDate(filterEnty.ordDate))
      pStmt.setDate(2, DateUtil.toSqlDate(filterEnty.deliveryDate))
      pStmt.setLong(3, filterEnty.projectID)
      pStmt.setInt(4, supplierNumber.intValue())

      var rs = pStmt.executeQuery()

      while (rs.next()) sb.append(rs.getBigDecimal(1)).append(",")
      if (sb.length() > 0) sb.delete(sb.length() - 1, sb.length())

    } catch {
      case sqlE: SQLException => {
        log.error("findOrdNoForSelPAXDSupplier failed due to ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("findOrdNoForSelPAXDSupplier failed")
        throw e
      }
    } finally {
      log.debug("findOrdNoForSelPAXDSupplier finally block")
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }

    //result
    sb.toString()
  } //end findOrdNoForSelPAXDSupplier
  
  
  
  def findDCSatSunHoliChecksForDC(DcNumber: Int): (Boolean,Boolean,Boolean )= {
    var satDayCheck =false
    var sunDayCheck =false
    var holiDayCheck =false
    var pStmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {
      val dcDelDateSatSunHoliChecksQuery =  "select dcclose_onsat, dcclose_onsun, dcclose_onholiday from zb_laeger where lief_nr=?"
      log.debug(" Query to check dc del date ok on sat , sun and holiday checks " + dcDelDateSatSunHoliChecksQuery)
      pStmt = con.prepareStatement(dcDelDateSatSunHoliChecksQuery)
      pStmt.setInt(1, DcNumber)
      var rs = pStmt.executeQuery()

      while (rs.next()) 
        {
        satDayCheck=rs.getBoolean("dcclose_onsat")
        sunDayCheck=rs.getBoolean("dcclose_onsun")
        holiDayCheck=rs.getBoolean("dcclose_onholiday")      
        }
    } catch {
      case sqlE: SQLException => {
        log.error("findDCSatSunHoliChecksForDC failed due to ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("findDCSatSunHoliChecksForDC failed")
        throw e
      }
    } finally {
      log.debug("findDCSatSunHoliChecksForDC finally block")
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }

    //result
   (satDayCheck,sunDayCheck,holiDayCheck) 
  } //end findDCSatSunHoliChecksForDC
  
  
/*To get IntraDayEntities*/
  def getIntrDayEntities4SA(filterEntity: SCFilterEntity):ListBuffer[SAExportEntity]={
      var con:Connection = null
      var pstmt: PreparedStatement = null
      var rs: ResultSet = null
      var saExportlist = new ListBuffer[SAExportEntity]()
     try {
       con=RootApp.datasource.getConnection()  
       pstmt = con.prepareStatement(intraDeldayQuery4SA)
       log.debug(intraDeldayQuery4SA+"Query for IntraDay Entities")
      pstmt.setInt(1, filterEntity.puar)
      pstmt.setDate(2, DateUtil.toSqlDate(filterEntity.ordDate))
      pstmt.setDate(3, DateUtil.toSqlDate(filterEntity.deliveryDate))
      pstmt.setInt(4,filterEntity.projectID.toInt)
       rs = pstmt.executeQuery()
      while (rs.next()) {
       saExportlist+=(new SAExportEntity(rs.getString("ord_typ"),
           rs.getString("dist_typ"),
           rs.getInt("art_nr"),
           rs.getInt("var"),
           rs.getInt("gebi_nr"),
           rs.getInt("lager_lief_nr")
           ,0,rs.getString("status_export_store"),
           rs.getString("status_export_mdls"),
           rs.getInt("suppNo"),
           rs.getFloat("soll_menge"),
           rs.getFloat("akt_menge"),
           rs.getInt("PROJEKTARTIKEL_XD_ID")
           ,rs.getInt("suppNo"),
           rs.getLong("tid"),
           rs.getLong("tid_lief"),
           rs.getInt("projekt_xd_id"),
          if(rs.getInt("IBC_KZ")==1)true else false,
           rs.getDate("bestell_dat"),
           rs.getDate("liefer_dat")
           ))  
      }    
    } catch {
      case sqlE: SQLException => {
        log.error("getIntrDayEntities4SA failed due to ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getIntrDayEntities4SA failed")
        throw e
      }
    } finally {
      log.debug("getIntrDayEntities4SA finally block")
       if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    saExportlist
  }
  
  
   /**
   * deallow_unexp_stk_ibc messages to table
   */
  def deallow_unexp_stk_ibc(orderDay:java.util.Date,delDate:java.util.Date,proArtId:Int,dcNo:Int) = {
     var cStmt: CallableStatement = null
     val con = RootApp.datasource.getConnection()     
     try{
    cStmt = con.prepareCall("{call zb150k01.deallow_unexp_stk_ibc(?,?,?,?)}")
    cStmt.setDate(1, DateUtil.toSqlDate(orderDay))
    cStmt.setDate(2, DateUtil.toSqlDate(delDate))
    cStmt.setInt(3, proArtId)
    cStmt.setInt(4, dcNo)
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
   
  /** Operation to Update IBC Details Information in save process  */

  def updateIBC(saArtEnty: ListBuffer[SAExportEntity]): Int = {
    var result = 0
    var status = ""
     val con = RootApp.datasource.getConnection()
    val pstmt: PreparedStatement = con.prepareStatement(UpdateProArtQuery)
    try {
      saArtEnty.foreach(suplEle => {  
        pstmt.setString(1, UFMUtils.trim(filterEnty.userID, 12))
        /** where Clause  */
        pstmt.setInt(2,suplEle.projArtId ) 
        pstmt.setLong(3,suplEle.tid) // new AKT_MENGE_1
        pstmt.setLong(4,suplEle.tid_lief) // new AKT_MENGE_1
        pstmt.addBatch()
      })
      pstmt.executeBatch()
    } catch {
      case sqlE: SQLException => {
        log.error("updateIBC operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("updateIBC operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of finally
    result
  } //end of updateOrderQty
    
  
  /** Differentiates order types for saving order comments */

  def saveOrderComments(orderNo: String, orderType: Integer, orderComment: String): Int = {
    var result = 0
    var pStmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    try {
      con.setAutoCommit(false)
      if (orderNo != null && orderNo.length() > 0) {
        if ((orderType == RootAppConstants.ORDER_TYPE_RUSH_ORDER || orderType == RootAppConstants.ORDER_TYPE_PRE_ORDER || orderType == RootAppConstants.ORDER_TYPE_DSD_ORDER
          || (orderType == RootAppConstants.ORDER_TYPE_BBXD_ORDER))) {
          log.debug(" save order comment query for " + orderType + " : " + saveOrderQuery)
          pStmt = con.prepareStatement(saveOrderQuery)

          pStmt.setString(1, orderComment)
          pStmt.setString(2, orderNo)

          pStmt.executeUpdate()
          con.commit()
          result = 1
        } else log.error("OrderType does not match in saveOrderComments  method call")
      } else log.error("OrderNumber and OrderComment required in saveOrderComments method call")
    } catch {
      case sqlE: SQLException => {
        log.error("save order comment query failed due to")
        con.rollback()
        throw sqlE
      }
      case e: Throwable => {
        log.error("save order comment query failed")
        con.rollback()
        throw e
      }
    } finally {
      log.debug("save order comments finally block")
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }

    result
  } //end saveOrderComments

  /**  Find Ordering Communication Data from ListBuffer*/

  def findOrderingCommunicationData(): ListBuffer[SCEntity] = {
    var scEntities: ListBuffer[SCEntity] = null
    val con = RootApp.datasource.getConnection()
    try {
      scEntities = filterEnty.ordType match {
        case RootAppConstants.DSD_TYP => getDSDSupplierInfo()
        
        case RootAppConstants.BBXD_TYP | RootAppConstants.RUSH_TYP => getBBXDorRUSHSupplierInfo()
        case RootAppConstants.STOC_TYP => getPreOrdSupplierInfo()
        case RootAppConstants.PRE_TYP_UPDT => getPreOrdSupplierInfoForUpdate()
        case RootAppConstants.BBXD_TYP_UPDT | RootAppConstants.RUSH_TYP_UPDT => getBBXDorRUSHSupplierUpdtInfo()
        case RootAppConstants.PRED_TYP => ListBuffer[SCEntity]()
        case null => getSupplierInfo()
        case _ => ListBuffer[SCEntity]()
      }
      con.setAutoCommit(false)
      scEntities = setsuppCommInfo(scEntities, con)
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("Load query failed of findOrderingCommunicationData() in SCGlue" ,sqlE)
      }
      case e: Exception => {
        log.error("Load query failed findOrderingCommunicationData() in SCGlue" ,e)
      }
    } finally {
      if (con != null) con.close()
    }
    scEntities
  } //end of findOrderingCommunicationData
  
  def findOrderingCommunicationData4Stock(): ListBuffer[SCEntity] = {
    var scEntities: ListBuffer[SCEntity] = null
    val con = RootApp.datasource.getConnection()
    try {
      scEntities = getPreOrdSupplierInfo4Stock
      con.setAutoCommit(false)
      scEntities = setsuppCommInfo(scEntities, con)
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("Load query failed of findOrderingCommunicationData4Stock() in SCGlue" ,sqlE)
      }
      case e: Exception => {
        log.error("Load query failed findOrderingCommunicationData4Stock() in SCGlue" ,e)
      }
    } finally {
      if (con != null) con.close()
    }
    scEntities
  } //end of findOrderingCommunicationData
  
  
   def findOrderingCommunicationData4StockSuppEx(): ListBuffer[SCEntity] = {
    var scEntities: ListBuffer[SCEntity] = null
    val con = RootApp.datasource.getConnection()
    try {
      scEntities = getPreOrdSupplierInfo4Stock4SupEx
      con.setAutoCommit(false)
      scEntities = setsuppCommInfo(scEntities, con)
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("Load query failed of findOrderingCommunicationData4StockSuppEx in SCGlue" ,sqlE)
      }
      case e: Exception => {
        log.error("Load query failed findOrderingCommunicationData4StockSuppEx in SCGlue" ,e)
      }
    } finally {
      if (con != null) con.close()
    }
    scEntities
  } //end of findOrderingCommunicationData
  
  /**  Find Ordering Communication Data from ListBuffer*/

  def findOrderingCommunicationDataForDsd(suppNumbers:StringBuffer): ListBuffer[SCEntity] = {
    var scEntities: ListBuffer[SCEntity] = null
    val con = RootApp.datasource.getConnection()
    try {
      
      scEntities = filterEnty.ordType match {
        case RootAppConstants.DSD_TYP => getDSDSupplierInfoForAutoExport(suppNumbers)
        case _ => ListBuffer[SCEntity]()
      }
      con.setAutoCommit(false)
      scEntities = setsuppCommInfo(scEntities, con)
      con.commit()
    } catch {
      case sqlE: SQLException => {
        log.error("Load query failed of findOrderingCommunicationData() in SCGlue" ,sqlE)
      }
      case e: Exception => {
        log.error("Load query failed findOrderingCommunicationData() in SCGlue" ,e)
      }
    } finally {
      if (con != null) con.close()
    }
    scEntities
  } //end of findOrderingCommunicationData

  /** setting default information of check boxes in Screen*/

  def setsuppCommInfo(suppList: ListBuffer[SCEntity], con: Connection) = {
    var addSupplier = false
    val resultList = ListBuffer[SCEntity]()
    val paxdSuppList = getPaxdSuppList(con)
    val vtoSuppList = getVTOSuppList(con)
    val ediSuppList = if(RootApp.considerNewEDI && suppList.size > 0) getEDISuppList(con,suppList.map(_.supNo).distinct.mkString(",")) else List[Int]()
    val check=  getScreenDefaultsNAutoExportDefaults(filterEnty.puar,con)
    suppList.foreach(supEnty => {
      addSupplier = true
     if (supEnty.supEmailInfo != null && !supEnty.supEmailInfo.equals("")) supEnty.isEmailCheck_=(true) else supEnty.isEmailCheck_=(false)

      if (supEnty.supFaxCInfo != null && supEnty.supFaxInfo != null) {
        if (supEnty.supEmailInfo == null || supEnty.supEmailInfo.equals("")) supEnty.isFaxCheck_=(true) else  supEnty.isFaxCheck_=(false)
      }
     
      if ((supEnty.supEmailInfo == null || supEnty.supEmailInfo.equals("")) && ((supEnty.supFaxInfo == null || supEnty.supFaxInfo.equals(""))))
        supEnty.isPdfCheck_=(true)
             
      if(check._2==true)supEnty.isPdfCheck_=(true) 
     
     supEnty.supEDI = if(RootApp.considerNewEDI) ediSuppList.contains(supEnty.supNo) else supEnty.supEDI    
     if (!filterEnty.isResendOnly && supEnty.supEDI && ediAllow && ((ediDSDAllow && filterEnty.ordType == RootAppConstants.ORDER_TYPE_DSD_ORDER) || (filterEnty.ordType != RootAppConstants.ORDER_TYPE_DSD_ORDER))) {
        supEnty.isEdiAllow_=(true)
        supEnty.isEdiCheck_=(true)
        supEnty.ediExpSuccess_=(false)
        supEnty.ediExpNotSuccessCounter_=(0)
        supEnty.isEDIAllowed_=(true)
        
    if(check._1==true &&(supEnty.supEmailInfo != null && !supEnty.supEmailInfo.equals("")))supEnty.isEmailCheck_=(true)else supEnty.isEmailCheck_=(false)
        
     
     if(check._3==true &&(supEnty.supFaxCInfo != null && supEnty.supFaxInfo != null))supEnty.isFaxCheck_=(true) else supEnty.isFaxCheck_=(false)
      }


      if (paxdSuppList.contains(supEnty.supNo)) supEnty.isPaxdSupplier_=(true)

      if (!filterEnty.isResendOnly && vtoSuppList.get(supEnty.supNo.toInt) != None) {
        supEnty.isVTOSupplier_=(true)
        supEnty.isVTOAllowed_=(false)
        supEnty.isVTOCheck_=(true)
        supEnty.vtoExpSuccess_=(false)
        supEnty.vtoExpNotSuccessCounter_=(0)
        supEnty.tradingOfcType_=(vtoSuppList.get(supEnty.supNo.toInt).get._1)
        supEnty.isVTOService_=(if(vtoSuppList.get(supEnty.supNo.toInt).get._2==1) true else false)
        
          if(check._1==true &&(supEnty.supEmailInfo != null && !supEnty.supEmailInfo.equals("")))supEnty.isEmailCheck_=(true) else supEnty.isEmailCheck_=(false) 
          
          if(check._3==true &&(supEnty.supFaxCInfo != null && supEnty.supFaxInfo != null))supEnty.isFaxCheck_=(true) else supEnty.isFaxCheck_=(false)
    
      }else if(filterEnty.isResendOnly && vtoSuppList.get(supEnty.supNo.toInt) != None) supEnty.isVTOCheck_=(true)

      resultList.foreach(ele => {
        ele.supNo == supEnty.supNo match {
          case true => {
            if (filterEnty.reqcomment == true && filterEnty.ordType != null && supEnty.ordNo != null && !supEnty.ordNo.equals("")) {
              ele.ordNumInCond_=(ele.ordNumInCond + "," + supEnty.ordNo)
            } else if (filterEnty.ordType == RootAppConstants.ORDER_TYPE_BBXD_ORDER_UPDATE || filterEnty.ordType == RootAppConstants.ORDER_TYPE_RUSH_ORDER_UPDATE) {
              ele.ordNumInCond_=(ele.ordNumInCond + "," + supEnty.ordNo)
            }
            addSupplier = false
          }
          case false => addSupplier = true
        }
      })
       (filterEnty.isFromAutoExport|| filterEnty.isFromFileUpload) match {
        case true =>{         
           if(check._5==true )supEnty.isPdfCheck_=(true) 
           if (!filterEnty.isResendOnly && supEnty.supEDI && ediAllow && ((ediDSDAllow && filterEnty.ordType == RootAppConstants.ORDER_TYPE_DSD_ORDER) || (filterEnty.ordType != RootAppConstants.ORDER_TYPE_DSD_ORDER))) {
           if(check._4==true &&(supEnty.supEmailInfo != null && !supEnty.supEmailInfo.equals("")))supEnty.isEmailCheck_=(true) else supEnty.isEmailCheck_=(false)  
           if(check._6==true &&(supEnty.supFaxCInfo != null && supEnty.supFaxInfo != null))supEnty.isFaxCheck_=(true) else supEnty.isFaxCheck_=(false)
        } 
           if(supEnty.isEmailCheck || supEnty.isFaxCheck || supEnty.isEdiCheck || supEnty.isVTOCheck) 1//nothing
          else if(filterEnty.parentView.equals("DSD_ORDER_NEW_VIEW")) supEnty.isEmailCheck = true 
      }
         case false =>//nothing
      }
      if(supEnty.isEmailCheck || supEnty.isFaxCheck || supEnty.isEdiCheck || supEnty.isVTOCheck) 1//nothing
      else  supEnty.isPdfCheck_=(true)
      if (addSupplier) resultList.+=(supEnty)
    })
      
   
     
    if (filterEnty.reqAdlMailAdrses || ((filterEnty.ordType == RootAppConstants.BBXD_TYP_UPDT || filterEnty.ordType == RootAppConstants.RUSH_TYP_UPDT) && getBBXDRUSHGlue.findBBXDRUSHUpdOrdArtList(true, true, "0", RootAppConstants.UPDATE_MODE_QUANTITY, "", con).size > 0)) {
      var emailSeparatedList = SCCommonUtil.getSteeringAndOrdRptsParams().emailLOV
      if (emailSeparatedList == null || emailSeparatedList.trim().equals("")) {
        emailSeparatedList = "dummy-email@metrosystems.net"
      }
      val mailAddresses = emailSeparatedList.split(";")
      mailAddresses.foreach(ele => {
        val scEnty = SCEntity(0, null, null, null, null, false, null, null, null, null, null, null, null)

        scEnty.supEmailInfo_=(ele)
        scEnty.isEmailCheck=true
        if (filterEnty.dcNo != 0) {
          scEnty.supNo_=(filterEnty.dcNo);
          scEnty.isPdfEnable_=(false);
          scEnty.isFaxEnable_=(false);
          scEnty.isOrdCommentEnable_=(false)
        }else{
           scEnty.isMultipleDCs_=(true)
           scEnty.selectedDCs_=(filterEnty.dcNos)
           scEnty.isPdfEnable_=(false);
           scEnty.isFaxEnable_=(false);
           scEnty.isOrdCommentEnable_=(false)
        }
        scEnty.frmEmailLOV_=(true)
        resultList.+=(scEnty)
      })
    }
    
    if(filterEnty.parentView == RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW && filterEnty.mode ==RootAppConstants.SEND_ORDER_MODE){
        val isExpStaus = BBXDRUSHGlue.checkExportControl(filterEnty, false)
        if(isExpStaus._1 && isExpStaus._2) filterEnty.saAssortExpStatus = 1
        else if(isExpStaus._1 ) filterEnty.saAssortExpStatus = 2
        
      }
    
    resultList
  } // end of setsuppCommInfo
  
  /*get the details on the basis of puar and fill the check boxes*/
  
 def  getScreenDefaultsNAutoExportDefaults(paur:Int,con:Connection):(Boolean,Boolean,Boolean,Boolean,Boolean,Boolean)={
   var rs:ResultSet=null
   var pStmt:PreparedStatement=null
   var ScreenEmail:Boolean=false
   var ScreenPdf:Boolean=false
   var ScreenFax:Boolean=false
   var AutoExportEmail:Boolean=false
   var AutoExportPdf:Boolean=false
   var AutoExportFax:Boolean=false
       try {
     
      log.debug(" Query for EmailFaxPdf " + EmailPdfFaxQry)
      pStmt = con.prepareStatement(EmailPdfFaxQry)
      pStmt.setInt(1,paur)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        ScreenEmail=if(rs.getInt("SCREEN_EMAIL")!=0)true else false
        ScreenPdf=if(rs.getInt("SCREEN_PDF")!=0)true else false
        ScreenFax=if(rs.getInt("SCREEN_FAX")!=0)true else false
        AutoExportEmail=if(rs.getInt("AUTOEXP_EMAIL")!=0)true else false
        AutoExportPdf=if(rs.getInt("AUTOEXP_PDF")!=0)true else false
        AutoExportFax=if(rs.getInt("AUTOEXP_FAX")!=0)true else false
      }

    } catch {
      case sqlE: SQLException => {
        log.error("getScreenDefaultsNAutoExportDefaults failed due to ")      
        throw sqlE
      }
      case e: Throwable => {
        log.error("getScreenDefaultsNAutoExportDefaults failed")        
        throw e
      }
    } finally {
      log.debug("getScreenDefaultsNAutoExportDefaults finally block")
     if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      
    }
   (ScreenEmail,ScreenPdf,ScreenFax,AutoExportEmail,AutoExportPdf,AutoExportFax)    
  }
  


  /**Get DSDSupplier Information from List*/

  def getDSDSupplierInfo(): ListBuffer[SCEntity] = {
    val params = ListBuffer[Int]()
    params.+=(filterEnty.supNo)
    val result = ListBuffer[SCEntity]()
    val result4Extra= ListBuffer[Int]()
    val finalResult= ListBuffer[SCEntity]()
    var subDc = ListBuffer[String]()
    filterEnty.reqcomment match {
      case true => {
        log.debug("DSD Query when requestComment true" + dsdOrdQryReqComment)
        result.++=(_load(dsdOrdQryReqComment, params.toList))
        log.debug("DSD Query when requestComment true" + dsdOrdQryReqComment4Extra)
         result4Extra.+=(filterEnty.supNo)
      }
      case false => {
        log.debug("DSD Query when requestComment false" + dsdOrdQry)
        result.++=(_load(dsdOrdQry, params.toList))
        log.debug("DSD Query when requestComment false" + dsdOrdQry4Extra)
         result4Extra.+=(filterEnty.supNo)

      }
       
    }
    finalResult++=(addMissingSuppliers(result4Extra,result))
    finalResult.foreach(ele => ele.ordNumInCond = ele.ordNo)
    if (!finalResult.isEmpty) {
      buildFaxInfo(finalResult)
      getDSDSubSupplierInfo(finalResult)
    }
    finalResult

  }

  def getDSDSupplier4Extra(): ListBuffer[Int] = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val con = RootApp.datasource.getConnection()
    var suppList = new ListBuffer[Int]()

    try {
      pStmt = con.prepareStatement(dsdOrdQryReqComment4Extra)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        suppList.+=(rs.getInt("supNo"))
      }

    } catch {
      case ex: SQLException => {
        log.error("getDSDSupplier4Extra error", ex)
      }
      case ex: IOException => {
        log.error("IO Exception in  getDSDSupplier4Extra")
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    suppList
  }
  
  def  getPreOrderSupplier4Extra(): ListBuffer[Int] = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val con = RootApp.datasource.getConnection()
    var suppList = new ListBuffer[Int]()

    try {
      val preOrderQuery=preOrdWhereQuery4Extra+filterEnty.getPreOrdWhereClause4Extra()
      pStmt = con.prepareStatement(preOrderQuery)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        suppList.+=(rs.getInt("supNo"))
      }

    } catch {
      case ex: SQLException => {
        log.error("getPreOrderSupplier4Extra error", ex)
      }
      case ex: IOException => {
        log.error("IO Exception in  getPreOrderSupplier4Extra")
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    suppList
  }

  def getSupplier4Extra(query: String): ListBuffer[Int] = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val con = RootApp.datasource.getConnection()
    var suppList = new ListBuffer[Int]()
    try {
      val preOrderQuery = query
      pStmt = con.prepareStatement(preOrderQuery)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        suppList.+=(rs.getInt("supNo"))
      }
    } catch {
      case ex: SQLException => {
        log.error("getSupplier4Extra error", ex)
      }
      case ex: IOException => {
        log.error("IO Exception in  getSupplier4Extra")
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    suppList
  }
  
  
  def getSupplierName(supNo:Int): SCEntity = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val con = RootApp.datasource.getConnection()
    var suppList = new ListBuffer[Int]()
    var ScEnty:SCEntity=null
    try {
      pStmt = con.prepareStatement(supNameQuery)
      pStmt.setInt(1, supNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        ScEnty=SCEntity(supNo,
         rs.getString("supName"),
          null,
          null,
          null,
          false,
          "",
          "",
          "",
          "",
          "",
          "",
          "")
      }
    } catch {
      case ex: SQLException => {
        log.error("getSupplierName error", ex)
      }
      case ex: IOException => {
        log.error("IO Exception in  getSupplierName")
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    ScEnty
  }

 /**Get DSDSupplier Information from List*/

  def getDSDSupplierInfoForAutoExport(supplierNumbers:StringBuffer): ListBuffer[SCEntity] = {
    val result = ListBuffer[SCEntity]()
    val result4Extra= ListBuffer[Int]()
    val finalResult= ListBuffer[SCEntity]()
    var subDc = ListBuffer[String]()
    val dsdOrdQryForAutoExp = getdsdOrdQryForAutoExp(supplierNumbers.toString())
    val dsdOrdQryForAutoExp4Extra = getdsdOrdQryForAutoExp4Extra(supplierNumbers.toString())
    filterEnty.reqcomment match {
      case true => {
        log.debug("DSD Query when requestComment true" + dsdOrdQryReqComment)
        result.++=(_load(dsdOrdQryReqComment, Nil ))
        log.debug("DSD Query when requestComment true" + dsdOrdQryReqComment4Extra)
         result4Extra.++=(supplierNumbers.toString().split(",").toList.map(_.toInt))
      }
      case false => {
        log.debug("DSD Query when requestComment false" + dsdOrdQryForAutoExp)
        result.++=(_load(dsdOrdQryForAutoExp, Nil))
        log.debug("DSD Query when requestComment false" + dsdOrdQryForAutoExp4Extra)
         result4Extra.++=(supplierNumbers.toString().split(",").toList.map(_.toInt))
      }
    }
    finalResult++=(addMissingSuppliers(result4Extra,result))
    if (!finalResult.isEmpty) {
      buildFaxInfo(finalResult)
      getDSDSubSupplierInfoForDsdAutoExp(finalResult)
    }
    finalResult
  } 
  
  
  //if supplier has sub warehouse then performed this procedure

  def getDSDSubSupplierInfo(result: ListBuffer[SCEntity]) {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val con = RootApp.datasource.getConnection()

    try {
      pStmt = con.prepareStatement(dsdOrdQrySubDc)
      pStmt.setInt(1, filterEnty.supNo)
      pStmt.setInt(2, filterEnty.supNo)
      pStmt.setInt(3, filterEnty.storeHierNo)
      pStmt.setInt(4, filterEnty.supNo)
      pStmt.setInt(5, filterEnty.storeHierNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        
        result.foreach { ele =>
          {
            log.debug("DSDSupplier has sub warehouse so enhencement process is performed")

            ele.addressStreet = rs.getString("addressStreet")
            ele.houseNumber = rs.getString("houseNumber")
            ele.postalCode = rs.getString("postalCode")
            ele.city = rs.getString("city")
            ele.area = if(rs.getString("area_desc")!= null) rs.getString("area_desc") else ""
          }
        }
      }
    } catch {
      case ex: SQLException => {
        log.error("sql query error" ,ex)
      }
      case ex: IOException => {
        log.error("IO Exception")
      }
    } finally {
      if(pStmt != null)pStmt.close()
      if(rs != null) rs.close()
      if(con != null) con.close()
    }
  }
  
  
  
  //if supplier has sub warehouse then performed this procedure

  def getDSDSubSupplierInfoForDsdAutoExp(result: ListBuffer[SCEntity]) {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    val con = RootApp.datasource.getConnection()

    try {
      pStmt = con.prepareStatement(dsdOrdQrySubDc)
      //val dsdOrdQrySubSuppForAutoExp = getdsdOrdQrySubDcForDsdAutoExp(supplierNumbers.toString())
        result.foreach { ele =>
          {
       
      pStmt.setInt(1, ele.supNo.toInt)
      pStmt.setInt(2, ele.supNo.toInt)
      pStmt.setInt(3, filterEnty.storeHierNo)
      pStmt.setInt(4, ele.supNo.toInt)
      pStmt.setInt(5, filterEnty.storeHierNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        
      
            log.debug("DSDSupplier has sub warehouse so enhencement process is performed")

            ele.addressStreet = rs.getString("addressStreet")
            ele.houseNumber = rs.getString("houseNumber")
            ele.postalCode = rs.getString("postalCode")
            ele.city = rs.getString("city")
            ele.area = if(rs.getString("area_desc")!= null) rs.getString("area_desc") else ""
          }
        }
      }
    } catch {
      case ex: SQLException => {
        log.error("sql query error" ,ex)
      }
      case ex: IOException => {
        log.error("IO Exception")
      }
    } finally {
      if(pStmt != null)pStmt.close()
      if(rs != null) rs.close()
      if(con != null) con.close()
    }
  }

  /**Get Pre Order Supplier Information from entity*/
   //UFM-531 supplier Exchange for OMSO for new generated stock orders
  def getPreOrdSupplierInfo4Stock(): ListBuffer[SCEntity] = {
    val result = ListBuffer[SCEntity]()
    val result4Extra = ListBuffer[Int]()
    val finalResult = ListBuffer[SCEntity]()
    filterEnty.reqcomment match {
      case true => {
        val preOrdQryReqOrdComment = preOrdQryHead + preOrdreq + filterEnty.getPreOrdWhereClause4Stock()
        log.debug("Pre order Query with reqest order commments exists" + preOrdQryReqOrdComment)
        result.++=(_load(preOrdQryReqOrdComment, Nil))
      }
      case false => {
        val preOrdQry = preOrdQryHead + preOrd + filterEnty.getPreOrdWhereClause4Stock()
        log.debug("Pre order Query with reqest order commments not exists" + preOrdQry)
        result.++=(_load(preOrdQry, Nil))
      }
    }
    finalResult ++= (addMissingSuppliers(result4Extra, result))
    if (!finalResult.isEmpty) buildFaxInfo(finalResult)
    val finalResult4OMSO = finalResult.map {
      ele =>
        ele.isFromStockOrder = true
        ele
    }
    finalResult4OMSO
  }

  /**Get Pre Order Supplier Information from entity*/
    //UFM-531 supplier Exchange for OMSO for new generated stock orders
  def getPreOrdSupplierInfo4Stock4SupEx(): ListBuffer[SCEntity] = {
    val result = ListBuffer[SCEntity]()
    val result4Extra = ListBuffer[Int]()
    val finalResult = ListBuffer[SCEntity]()
    filterEnty.reqcomment match {
      case true => {
        val preOrdQryReqOrdComment = preOrdQryHead + preOrdreq + filterEnty.getPreOrderExtraQuery()
        log.debug("Pre order Query with reqest order commments exists" + preOrdQryReqOrdComment)
        result.++=(_load(preOrdQryReqOrdComment, Nil))
      }
      case false => {
        val preOrdQry = preOrdQryHead + preOrd + filterEnty.getPreOrderExtraQuery()
        log.debug("Pre order Query with reqest order commments not exists" + preOrdQry)
        result.++=(_load(preOrdQry, Nil))
      }
    }
    finalResult ++= (addMissingSuppliers(result4Extra, result))
    if (!finalResult.isEmpty) buildFaxInfo(finalResult)
    finalResult
  }

  
  
  
 
  

  

  /**Get Pre Order Supplier Information from entity*/

  def getPreOrdSupplierInfo(): ListBuffer[SCEntity] = {
    val result = ListBuffer[SCEntity]()
    val result4Extra= ListBuffer[Int]()
    val finalResult= ListBuffer[SCEntity]()
    filterEnty.reqcomment match {
      case true => {
          val preOrdQryReqOrdComment = preOrdQryHead + preOrdreq + filterEnty.getPreOrdWhereClause()
          val preOrdQryReqOrdComment4Extra = preOrdQryHead4Extra + preOrdreq4Extra + filterEnty.getPreOrdWhereClause4Extra()
        log.debug("Pre order Query with reqest order commments exists" + preOrdQryReqOrdComment)
        result.++=(_load(preOrdQryReqOrdComment, Nil))
        log.debug("Pre order Query with reqest order commments exists" + preOrdQryReqOrdComment4Extra)
         result4Extra.++=(getSupplier4Extra(preOrdQryReqOrdComment4Extra))
       }
      case false => {
        val preOrdQry = preOrdQryHead + preOrd + filterEnty.getPreOrdWhereClause()
        val preOrdQry4Extra = preOrdQryHeadReq4Extra + preOrd4Extra + filterEnty.getPreOrdWhereClause4ExtraCorrection()
        log.debug("Pre order Query with reqest order commments not exists" + preOrdQry)
        result.++=(_load(preOrdQry, Nil))
        log.debug("Pre order Query with reqest order commments not exists" + preOrdQry4Extra)
         result4Extra.++=(getSupplier4Extra(preOrdQry4Extra))

      }
    }
    finalResult++=(addMissingSuppliers(result4Extra,result))
    if (!finalResult.isEmpty) buildFaxInfo(finalResult)
    finalResult
  }

  
   
  val preOrdWhereQuery4Extra="""
   SELECT DISTINCT          
            stoc.lief_nr as supNo        
            FROM
             zb_bestellung stoc
            , zb_lief_bestellung zlb
            WHERE
            1=1
            AND stoc.bestell_typ = 'STOC'
   """
 
  
  /**Get Pre Order Supplier Information for Update from List*/

  def getPreOrdSupplierInfoForUpdate(): ListBuffer[SCEntity] = {
    val preOrdQry = preOrdQryHead + filterEnty.getPreOrdWhereClauseForUpdate() + preOrdUpdMid + filterEnty.getPreUpdtQry() + preOrdTailUpdt
    val preOrdQry4Extra = preOrdQryHead4Extra  + preOrdUpMid4Extra + filterEnty.getPreUpdtQry() + preOrdTailUpdt4Extra
    log.debug("Pre order Query update with reqest order commments not exists" + preOrdQry)
    val result = ListBuffer[SCEntity]().++=(_load(preOrdQry, Nil))
    log.debug("Pre order Query update with reqest order commments not exists" + preOrdQry4Extra)
    val result4Extra = ListBuffer[Int]().++=(getSupplier4Extra(preOrdQry4Extra))
    val finalResult= ListBuffer[SCEntity]().++=(addMissingSuppliers(result4Extra,result))
    if (!finalResult.isEmpty) buildFaxInfo(finalResult)
    finalResult
  }

  def addMissingSuppliers(first: ListBuffer[Int], second: ListBuffer[SCEntity]): ListBuffer[SCEntity] = {
    first.foreach { ele =>
      {
        if (second.filter(mEle => mEle.supNo == ele).isEmpty) {
          second.+=(getSupplierName(ele))
        }
      }
    }
    second
  }

  /**Get BBXD or RUSH Supplier Information from List*/

  def getBBXDorRUSHSupplierInfo(): ListBuffer[SCEntity] = {
    val result = ListBuffer[SCEntity]()
    val result4Extra = ListBuffer[Int]()
    val finalResult= ListBuffer[SCEntity]()
    val rushBbxdQry = rushBbxdOrdHead + rushBbxdOrdQryOne + filterEnty.getWhereClause() + rushBbxdOrdQryTwo + rushBbxdOrdTail
    log.debug("BBXD or RUSH Query" + rushBbxdQry)
    result.++=(_load(rushBbxdQry, Nil))   
    val rushBbxdQry4Extra=rushBbxdOrdHead4Extra+rushBbxdOrdQryOne + filterEnty.getWhereClause()  + rushBbxdOrdTail4Extra
    log.debug("BBXD or RUSH Query" + rushBbxdQry4Extra)
    result4Extra.++=(getSupplier4Extra(rushBbxdQry4Extra)) 
    finalResult++=(addMissingSuppliers(result4Extra,result))
    finalResult.foreach(ele => ele.ordNumInCond = ele.ordNo)
    if (!finalResult.isEmpty) buildFaxInfo(finalResult)
    finalResult
  }

  /**Get BBXD or RUSH Supplier Updated Information from List*/

  def getBBXDorRUSHSupplierUpdtInfo(): ListBuffer[SCEntity] = {
    val result = ListBuffer[SCEntity]()
    val result4Extra = ListBuffer[Int]()
    val finalResult = ListBuffer[SCEntity]()
    val rushBbxdUpdtQry = rushBbxdOrdHead + rushBbxdUpdt + rushBbxdOrdQryOne + filterEnty.getWhereClauseUpdt() + rushBbxdOrdQryTwo + filterEnty.getRushBbxdUpdt()
    log.debug("BBXD or RUSH Query Update" + rushBbxdUpdtQry)
     result.++=(_load(rushBbxdUpdtQry, Nil))
    val rushBbxdUpdtQry4Extra = rushBbxdOrdHead4Extra + rushBbxdUpdt + rushBbxdOrdQryOne + filterEnty.getWhereClauseUpdt() + filterEnty.getRushBbxdUpdt4Extra()
    result4Extra.++=(getSupplier4Extra(rushBbxdUpdtQry4Extra))
    finalResult++=(addMissingSuppliers(result4Extra,result))
    finalResult.foreach(ele => ele.ordNumInCond = ele.ordNo)
    if (!finalResult.isEmpty) buildFaxInfo(finalResult)
    finalResult
  }

  /**Get Supplier Information from List*/

  def getSupplierInfo(): ListBuffer[SCEntity] = {
    val params = ListBuffer[Int]()
    params.+=(filterEnty.dcNo)
    log.debug("Supplier info Query " + supInfoQry)
    val result = ListBuffer[SCEntity]().++=(_load(supInfoQry, params.toList))
    log.debug("Supplier info Query " + supInfoQry4Extra)
    val result4Extra = ListBuffer[Int]().+=(filterEnty.dcNo.toInt)
    val finalResult = ListBuffer[SCEntity]().++=(addMissingSuppliers(result4Extra,result))
    finalResult
  }

  /**Get Supplier Information from List*/

  def getDcInfo(dcNo: Int): ListBuffer[SCEntity] = {
    val params = ListBuffer[Int]()
    params.+=(dcNo)
    log.debug("Supplier info Query " + supInfoQry)
    val result = ListBuffer[SCEntity]().++=(_load(supInfoQry, params.toList))

    result
  }
def setSupplierMoq(art:Int,vaar:Int,gebi:Int,suppNo:Int):scala.math.BigDecimal=
  {
     var result:BigDecimal = null
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    var rs: java.sql.ResultSet = null
    try {
      log.debug(" qry4InSupplierMoq :=>" + qry4InSupplierMoq)
      pstmt = con.prepareStatement(qry4InSupplierMoq)
      pstmt.setInt(1, art)
      pstmt.setInt(2, vaar)
      pstmt.setInt(3, gebi)
      pstmt.setInt(4, suppNo) //START_DAT   
      rs = pstmt.executeQuery()
      if(rs.next())
      {
        result = rs.getBigDecimal("moq")
      }

     }catch {
      case sqlE: SQLException => {
        log.error("setSupplierMoq() =>   setSupplierMoq() SQL operation is failed:", sqlE)
       
        throw sqlE
      }
      case e: Exception => {
        log.error("setSupplierMoq() =>  setSupplierMoq() operation is failed:", e)
        
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    result
    
  } 
  
 /* Getting New Deliveryday Dc instead order DC */ 
  def getDeliveryDc(dcNum:Int, suppNo:Int):Int = {
      val con = RootApp.datasource.getConnection() 
      var pStmt: PreparedStatement = null
      var rs: ResultSet = null
      var deldayDC= 0
    try { 
       pStmt = con.prepareStatement("SELECT OD.ORD_DC, OD.ORD_DC_NAME, OD.DEL_DC, OD.DEL_DC_NAME, OD.COMM_SUPP, OD.COMM_SUPP_NAME FROM ZB_ORDER_DELIVERY_DC_SUPP OD where 1=1 AND  OD.ORD_DC =?  AND  OD.COMM_SUPP = ? " )
      pStmt.setInt(1, dcNum)
      pStmt.setInt(2, suppNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
       deldayDC = rs.getInt("DEL_DC")
      } //end of while     
    } catch {
      case sqlE: Exception => {
        log.error("Searching  new Deliver day DC for stock order   is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Searching  new Deliver day DC for stock order is failed:" ,e)
        throw e
      }
    }
    finally {
      if (con != null) con.close()
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close() 
    }
  deldayDC
  }

  /**Send Order Notify Document to Supplier from List*/

  def sendOrderNotifyDocumentToSupplier(scEntities: SCEntity, mode: String, documentModeType: Int, commWay: Int, attachment: Array[Byte], clientMessage: HashMap[String, HashMap[String, String]],
      mailText: String, test_subj_prefix: String, subj: String,isAutoExport:Boolean,isPDFChecked:Boolean, con: Connection): ListBuffer[String] = {
    var emailMessages = ListBuffer[String]()
    try {
      var subject = subj
      var userMailAdress= if(filterEnty.userID.equalsIgnoreCase("AUTO_EXPORT")) senderEmail4AutoExp else  senderEmailIdbyUserId
      var emailmsgs = ListBuffer[String]()
      var faxmsgs = ListBuffer[String]()
      val documentHolder = new DocumentHolder(EmailConstants.DOCTYP_XLS, attachment, null)

      mode match {
        case RootAppConstants.NOTIFY_MODE => {
          documentModeType match {
            case (RootAppConstants.BBXD_ORDER_NOTIFY_DOCUMENT | RootAppConstants.RUSH_ORDER_NOTIFY_DOCUMENT) => { setDesc(proLoader.getKeyVal("notify_order_filename"), RootAppConstants.REPORT_EXCEL, documentHolder) }
            case (RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT | RootAppConstants.PRE_ORDER_NOTIFY_DOCUMENT_OM) => { setDesc(proLoader.getKeyVal("notify_preorder_filename"), RootAppConstants.REPORT_EXCEL, documentHolder) }
            case RootAppConstants.DSD_ORDER_NOTIFY_DOCUMENT => { setDesc(proLoader.getKeyVal("notify_dsdorder_filename"), RootAppConstants.REPORT_EXCEL, documentHolder) }
          }
        }
        case (RootAppConstants.SEND_ORDER_MODE | RootAppConstants.UPDATE_MODE_PRICE | RootAppConstants.UPDATE_MODE_QUANTITY) => {
          documentModeType match {
            case (RootAppConstants.BBXD_ORDER_DOCUMENT | RootAppConstants.RUSH_ORDER_DOCUMENT) => { setDesc(proLoader.getKeyVal("order_filename"), RootAppConstants.REPORT_PDF, documentHolder) }
            case RootAppConstants.PRE_ORDER_DOCUMENT => {  setDesc(proLoader.getKeyVal("preorder_filename"), RootAppConstants.REPORT_PDF, documentHolder) }
            case RootAppConstants.DSD_ORDER_DOCUMENT => { setDesc(proLoader.getKeyVal("dsd_order_filename"), RootAppConstants.REPORT_PDF, documentHolder) }
            case (RootAppConstants.BBXD_ORDER_UPDATE_DOCUMENT | RootAppConstants.RUSH_ORDER_UPDATE_DOCUMENT) => { setDesc(proLoader.getKeyVal("orderUpdate_filename"), RootAppConstants.REPORT_PDF, documentHolder) }
            case RootAppConstants.PRE_ORDER_UPDATE_DOCUMENT => { setDesc(proLoader.getKeyVal("preOrderUpdate_filename"), RootAppConstants.REPORT_PDF, documentHolder) }
            case RootAppConstants.QUANTITY_CHANGE_REPORT_DOCUMENT => { setDesc(proLoader.getKeyVal("orderUpdate_filename"), RootAppConstants.REPORT_EXCEL, documentHolder) }
            case _ => log.info(" mode is not matched " + mode)
          }
        }
      }

      var eMailAddress = RootApp.isTestMailAdd.trim()
            
      var faxMailAddress = RootApp.isTestFaxNum.trim()
      val faxDomain = RootApp.isFaxDomain.trim()
      val testFaxUser = RootApp.isTestFaxUser.trim()

      if (!testFaxUser.equalsIgnoreCase("N")) {
        userMailAdress = testFaxUser
        subject = test_subj_prefix + subject
      }

      if (eMailAddress.isEmpty() || eMailAddress.equalsIgnoreCase("N")) eMailAddress = scEntities.supEmailInfo

      if (faxMailAddress.isEmpty() || faxMailAddress.equalsIgnoreCase("N")) faxMailAddress = scEntities.fax

      if ((commWay == RootAppConstants.EMAIL)&&(scEntities.isEmailCheck)) {
        if (eMailAddress == null || eMailAddress.isEmpty() || eMailAddress.equalsIgnoreCase("N"))
          emailmsgs.+=("noEmailAddressFound")
        else{
          log.info("Parameters sending while Mail Communication  Mail Subject:" + subject + "Sender Mail ID:" + userMailAdress + " Recipient  email address: " + eMailAddress)
        emailmsgs = sendMailWithAttachment(documentHolder, subject, eMailAddress, scEntities.supName, userMailAdress, mailText, clientMessage)
      }
        }
      if (commWay == RootAppConstants.FAX) {
        if (faxMailAddress == null || faxMailAddress.isEmpty() || faxMailAddress.equalsIgnoreCase("N")){
          faxmsgs.+=("noFaxNumberFound")
          scEntities.faxStatus = RootAppConstants.FAX_STATUS_ERROR
        }
        else if(faxDomain == null || faxDomain.isEmpty() || faxDomain.equalsIgnoreCase("N")) {
        faxmsgs.+=("noFaxDomainFound")
        scEntities.faxStatus = RootAppConstants.FAX_STATUS_ERROR
        }
        else {
          faxMailAddress = faxMailAddress + (if (faxDomain.equalsIgnoreCase("N")) "" else faxDomain.trim())
          log.info("Parameters sending while FAX Communication  Mail Subject:" + subject + "Sender Mail ID:" + userMailAdress + " Recipient  FAX address: " + faxMailAddress)
          faxmsgs = sendFAXWithAttachment(documentHolder, subject, faxMailAddress, scEntities.supName, userMailAdress, mailText, clientMessage)
          if(clientMessage != null && clientMessage.size >0 ) scEntities.faxStatus = RootAppConstants.FAX_STATUS_FAXED
        }
      }
      if(isAutoExport && isPDFChecked) {           
           eMailAddress=emailId4AutoExp
            log.info("Parameters sending while Mail Communication  Mail Subject:" + subject + "Sender Mail ID:" + userMailAdress + " Recipient  email address: " + eMailAddress)
        emailmsgs.++=(sendMailWithAttachmentForAutoexp(documentHolder, subject, eMailAddress, scEntities.supName, userMailAdress, mailText, clientMessage))
          }
      if (emailmsgs != null && !emailmsgs.isEmpty) {
        emailMessages.++=(emailmsgs)
      }
      if (faxmsgs != null && !faxmsgs.isEmpty) {
        emailMessages.++=(faxmsgs)
      }

      mode match {

        case (RootAppConstants.SEND_ORDER_MODE | RootAppConstants.UPDATE_MODE_PRICE | RootAppConstants.UPDATE_MODE_QUANTITY) => {
          var address = false
          if (commWay == RootAppConstants.EMAIL && scEntities.isEmailCheck && clientMessage.size > 0) address = true

          if ((documentModeType == RootAppConstants.BBXD_ORDER_DOCUMENT || documentModeType == RootAppConstants.RUSH_ORDER_DOCUMENT) && address) {
            var orderWay = 0
            var orderType: String = null
            if (commWay == RootAppConstants.FAX) orderWay = RootAppConstants.STATUS_ORDER_ORDERED_BY_FAX
            else orderWay = RootAppConstants.STATUS_ORDER_ORDERED_BY_EMAIL
            if (documentModeType == RootAppConstants.BBXD_ORDER_DOCUMENT) orderType = RootAppConstants.ORDER_TYPE_BBXD_ORDER_STRING
            else if (documentModeType == RootAppConstants.RUSH_ORDER_DOCUMENT) orderType = RootAppConstants.ORDER_TYPE_RUSH_ORDER_STRING
            //setOrderCommWay( orderWay, orderNrList, con)
            scEntities.commWayStatus_=( getCumulatedOrderType(scEntities.commWayStatus, orderWay))

          }
        }
        case _ => log.info(" mode is not matched " + mode)
      }
      

    } catch {
      case sqlE: SQLException => {
        log.error("sendOrderNotifyDocumentToSupplier() has Failed" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("sendOrderNotifyDocumentToSupplier() has Failed" ,e)
        throw e
      }
    } finally {
    }
    emailMessages
  } //end of sendOrderNotifyDocumentToSupplier
  
   
  /**get the Email address*/
  def  getEmail4AutoExport(puar: Int):String={
    val EmailCheckQuery="select EMAIL_NAME as Email from zb_eksg_xd where eksg=?"
    val con = RootApp.datasource.getConnection()
    var pStmt:PreparedStatement = null
    var rs: ResultSet = null
    var isEmailIdExists=false
    var email="" 
    try{
      pStmt = con.prepareStatement(EmailCheckQuery)
      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
       while (rs.next()) {
       email=rs.getString("Email")
       }
      if((email!=null)&& (!(email.equals("")))){
     email=   email.split(";")(0)
      }
     }
   catch {
      case sqlE: SQLException => {
        log.error("checkIfEmailExists() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("checkIfEmailExists() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close()
    }
    
    
    email
  }
  
  

  /**Set the Order Fax Status for Supplier Number for New Supplier Assignment screen*/

  /*def setOrderFaxStatusForSupplierNumber(newFaxStatus: String, con: Connection, orderIdList:List[Long]) = {
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      
      
       pstmt = con.prepareStatement("update zb_bestellung  set fax_status = ? ,aend_pers_nr = ?  , letz_aend_dat = sysdate "
          + " where tid = ? ")
          orderIdList.foreach(orderId => {
              pstmt.setString(1, newFaxStatus.trim())
        pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setLong(3, orderId)
        pstmt.addBatch()
          })
          pstmt.executeBatch()
        
      var ordInCondition: String = ""
      val setOrdFaxStatusQuery = getOrdNumsQry + getClauseForSetOrdFaxStatusNew(includeNullQuantities, oldFaxStatus)
      log.debug("setOrderFaxStatusForSupplierNumberNew" + setOrdFaxStatusQuery)
      pstmt = con.prepareStatement(setOrdFaxStatusQuery)

      pstmt.setDate(1, DateUtil.toSqlDate(deliveryDate)) // Delivery date
      pstmt.setInt(2, cycle) // cut-off time
      pstmt.setLong(3, supplierNumber) // supplier number
      pstmt.setLong(4, projectID) // projectId
      pstmt.setInt(5, salesLineHierarchyNr) // SLHierLfd
      pstmt.setDate(6, DateUtil.toSqlDate(orderDate)) // Order date
      pstmt.setString(7, RootAppConstants.ORDER_TYPE_BBXD_SUPPLIER_ORDER_STRING_UFMPLUS) // ordertype

       pstmt.setDate(1, DateUtil.toSqlDate(deliveryDate))
      pstmt.setInt(2, cycle)
      pstmt.setLong(3, supplierNumber)
      pstmt.setLong(4, projectID)
      pstmt.setInt(5, salesLineHierarchyNr)
      pstmt.setDate(6, DateUtil.toSqlDate(orderDate))
      pstmt.setInt(7, cycle)
      pstmt.setDate(8, DateUtil.toSqlDate(deliveryDate))
      pstmt.setString(9, RootAppConstants.ORDER_TYPE_BBXD_ORDER_STRING)
      rs = pstmt.executeQuery()
      while (rs.next) {
        ordInCondition = rs.getString("ordNum") + ","
      } //end of while
      if (ordInCondition.size > 0) ordInCondition = ordInCondition.substring(0, ordInCondition.length - 1)
      if (ordInCondition.size > 0 && newFaxStatus != null && "".compareTo(newFaxStatus) != 0) {
        val pstmt: PreparedStatement = con.prepareStatement("update zb_bestellung  set fax_status = ? ,aend_pers_nr = ?  , letz_aend_dat = sysdate "
          + " where tid IN  (" + ordInCondition + ")")
        pstmt.setString(1, newFaxStatus.trim())
        pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.executeUpdate()
      }

    } catch {
      case e: Exception => {
        log.error("setOrderFaxStatusForSupplierNumberNew has failed of SCGlue" ,e)
        throw e

      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
  }
*/
  /**Update Order Fax Status*/

  /*def updateOrderFaxStatus(newFaxStatus: String, orderNrList: List[Long], con: Connection) {
    log.debug("updateOrderFaxStatus" + newFaxStatus)
    val pstmt: PreparedStatement = con.prepareStatement(updOrdFAXStatusQry)
    try {
      orderNrList.foreach(ordNr => {
      pstmt.setString(1, newFaxStatus)
      pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
      pstmt.setLong(3, ordNr)
      pstmt.addBatch()
      })
      pstmt.executeBatch()
    } catch {
      case e: Exception => {
        log.error("updateOrderFaxStatus has failed")
        throw e

      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally
  }
*/
  /**Set The Order Type For Supplier Number*/

  /*def setOrderCommWay(orderWay: Int, orderList: List[Long], con: Connection) {
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val bestArtInfo = ListBuffer[(Long, Int)]()
    try {
      pstmt = con.prepareStatement(getBesttArtQry(orderList))
      log.info("getBesttArtQry " + getBesttArtQry(orderList))
      rs = pstmt.executeQuery()
      while (rs.next()) {
        bestArtInfo.+=((rs.getLong("ordNum"), rs.getInt("ordArt")))
      } //end of while

      pstmt = con.prepareStatement("update zb_bestellung set bestell_art = ?, letz_aend_dat = sysdate WHERE bestell_nr = ?")
      bestArtInfo.foreach(ele => {
        pstmt.setInt(1, getCumulatedOrderType(ele._2, orderWay))
        pstmt.setLong(2, ele._1)
        pstmt.addBatch()
      })
      pstmt.executeBatch()
      pstmt.clearBatch()
      pstmt.clearParameters()
      log.info("end of setOrderCommWay ")

    } catch {
      case e: Exception => {
        log.error("setOrderTypeForSupplierNumber has failed of SCGlue")
        throw e

      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
  }
*/
  /**Get The Order Types from List like bbxd or paxd*/

    def getOrderTypes(currentOrderType: Int): ListBuffer[Int] = {
    val orderTypes = new ListBuffer[Int]()
    var orderTypeVal: Int = 0
    if (currentOrderType != 0) orderTypeVal = currentOrderType
    

    if (orderTypeVal >= RootAppConstants.STATUS_ORDER_ORDERED_BY_EDI) {
      orderTypes.+=(RootAppConstants.STATUS_ORDER_ORDERED_BY_EDI)
      orderTypeVal = orderTypeVal - RootAppConstants.STATUS_ORDER_ORDERED_BY_EDI
    }
    if (orderTypeVal>=RootAppConstants.STATUS_ORDER_ORDERED_BY_PDF) {
      orderTypes.+=(RootAppConstants.STATUS_ORDER_ORDERED_BY_PDF)
      orderTypeVal = orderTypeVal - RootAppConstants.STATUS_ORDER_ORDERED_BY_PDF
    }
    if (orderTypeVal>=RootAppConstants.STATUS_ORDER_ORDERED_BY_FAX) {
      orderTypes.+=(RootAppConstants.STATUS_ORDER_ORDERED_BY_FAX)
      orderTypeVal = orderTypeVal - RootAppConstants.STATUS_ORDER_ORDERED_BY_FAX
    }
    if (orderTypeVal>=RootAppConstants.STATUS_ORDER_ORDERED_BY_EMAIL) {
      orderTypes.+=(RootAppConstants.STATUS_ORDER_ORDERED_BY_EMAIL)
      orderTypeVal = orderTypeVal  - RootAppConstants.STATUS_ORDER_ORDERED_BY_EMAIL
    }
    orderTypes
  }
  /**Get The Cumulated Order Type*/

  def getCumulatedOrderType(currentStatus: Int, orderTypeToSet: Int): Int = {
    val orderTypes = getOrderTypes(currentStatus)
    var cumulatedOrderType = 0
    var orderTypeExists = false

    if (!orderTypes.isEmpty) {
      orderTypes.foreach(orderType => {
        if (orderTypeToSet.compareTo(orderType) == 0) {
          orderTypeExists = true;
        }
        cumulatedOrderType = cumulatedOrderType + orderType
      })
    }
    if (orderTypes.isEmpty || !orderTypeExists)
      cumulatedOrderType = cumulatedOrderType + orderTypeToSet

    cumulatedOrderType
  }

  /**Get The Clause For Set The Order Type*/

  def getClauseForSetRushOrdType(projectID: Long, dcNumber: Int, puar: Integer, orderNumberInCondition: String,
    cycle: Integer, includeNullQuantities: Boolean, salesLineID: Int, orderDate: Date, deliveryDate: Date, orderType: String): StringBuffer = {
    var queryString = new StringBuffer()
    if (projectID != 0)
      queryString.append(" AND orders.PROJEKT_XD_ID  = " + projectID)

    if (dcNumber != 0)
      queryString.append("  AND bestell.LAGER_LIEF_NR =  " + dcNumber)
    if (puar != 0) {
      queryString.append(" and pro.projekt_xd_id = orders.PROJEKT_XD_ID AND pro.eksg_xd_id = puar.eksg_xd_id")
      queryString.append("  AND puar.eksg = " + puar)
    }
    if (orderNumberInCondition != null && orderNumberInCondition.length() > 0)
      queryString.append(" AND orders.LIEF_BESTELL_NR IN (" + orderNumberInCondition + ") ")
    if (cycle != null) {
      queryString.append(" AND orders.ERSTE_ZWEITE_LIEF_KZ = " + cycle)
      queryString.append(" AND  bestell.ERSTE_ZWEITE_LIEF_KZ =  " + cycle)
    }

    queryString.append(" AND beststatus.PROJEKT_VL_XD_ID = prosl.PROJEKT_VL_XD_ID AND prosl.vl_id = slu.vl_id ")
    queryString.append(" AND slu.hier_lfd = " + salesLineID)
    queryString.append(" AND beststatus.BESTELL_DAT = \'" + DateUtil.getQueryDate(orderDate) + "\'")
    queryString.append(" AND bestell.LIEFER_DAT = \'" + DateUtil.getQueryDate(deliveryDate) + "\'")
    queryString.append(" AND beststatus.BESTELL_TYP = '" + orderType + "'")
    queryString.append(" AND (orders.status = '" + RootAppConstants.STATUS_NEW + "' OR orders.status ='" + RootAppConstants.STATUS_NOTIFIED + "')")

    if (!includeNullQuantities) {
      queryString.append(" AND (NVL(bestartlief.akt_menge_1,0) + NVL(bestartlief.AKT_MENGE_2,0) + NVL(bestartlief.AKT_MENGE_3,0) + NVL(bestartlief.AKT_MENGE_4,0)) > 0  ");
    }

    queryString
  } //end of getClauseForSetRushOrdType

  /**Get Clause For Set Order Type*/

  def getClauseForSetOrdType(projectID: Long, dcNumber: Int, orderNumberInCondition: String,
    includeNullQuantities: Boolean, orderType: String): StringBuffer = {
    var queryString = new StringBuffer()

    if (projectID != 0)
      queryString.append(" AND zb.projekt_xd_id =" + projectID)
    if (dcNumber != 0)
      queryString.append(" AND zb.lager_lief_nr = " + dcNumber)
    if (orderNumberInCondition != null && orderNumberInCondition.length() > 0) {
      queryString.append(" AND zb.bestell_nr IN (")
      queryString.append(orderNumberInCondition)
      queryString.append(")")
    }
    queryString.append(" AND zb.bestell_typ ='" + RootAppConstants.ORDER_TYPE_RUSH_SUPPLIER_ORDER_STRING_UFMPLUS + "'")
    queryString.append(" AND (zb.bestell_status = '" + RootAppConstants.STATUS_NEW + "'" + " OR zb.bestell_status ='" + RootAppConstants.STATUS_NOTIFIED + "')")
    queryString.append(" AND zb.tid = zbbkz.tid_lief")
    queryString.append(" AND zb.tid = zblief.tid")
    if (!includeNullQuantities) {
      queryString.append(" AND (NVL(zbbkz.akt_menge_1,0) + NVL(zbbkz.akt_menge_2,0) + NVL(zbbkz.akt_menge_3,0) + NVL(zbbkz.akt_menge_4,0)) > 0 ")
    }

    queryString
  } //end of getClauseForSetOrdType

/*  *//**Get Clause For Set Order Type*//*

  def getClauseForSetBBXDOrdType(projectID: Long, dcNumber: Int, orderNumberInCondition: String,
    cycle: Integer, includeNullQuantities: Boolean, salesLineID: Int, orderDate: Date, deliveryDate: Date, orderType: String): StringBuffer = {
    var queryString = new StringBuffer()

    if (projectID != 0)
      queryString.append(" AND zb.projekt_xd_id =" + projectID)
    if (dcNumber != 0)
      queryString.append(" AND zb.lager_lief_nr = " + dcNumber)
    if (orderNumberInCondition != null && orderNumberInCondition.length() > 0) {
      queryString.append(" AND zb.bestell_nr IN (")
      queryString.append(orderNumberInCondition)
      queryString.append(")")
    }
    queryString.append("and zb.ERSTE_ZWEITE_LIEF_KZ = " + cycle)
    queryString.append(" AND zb.bestell_typ ='" + RootAppConstants.ORDER_TYPE_BBXD_SUPPLIER_ORDER_STRING_UFMPLUS + "'")
    queryString.append(" AND (zb.bestell_status = '" + RootAppConstants.STATUS_NEW + "'" + " OR zb.bestell_status ='" + RootAppConstants.STATUS_NOTIFIED + "')")
    queryString.append(" AND zb.tid = zbbkz.tid_lief")
    queryString.append(" AND zb.tid = zblief.tid")
    if (!includeNullQuantities) {
      queryString.append(" AND (NVL(zbbkz.akt_menge_1,0) + NVL(zbbkz.akt_menge_2,0) + NVL(zbbkz.akt_menge_3,0) + NVL(zbbkz.akt_menge_4,0)) > 0 ")
    }

    queryString
  } //end of getClauseForSetOrdType

*/  /**Get Clause For Set Order Fax Status for Supplier Communication*/

  def getClauseForSetOrdFaxStatusNew(includeNullQuantities: Boolean, oldFaxStatus: String): StringBuffer = {
    var queryString = new StringBuffer()

    if (oldFaxStatus != null && "".compareTo(oldFaxStatus) != 0) {
      queryString.append(" AND dist.fax_status IN ('" + oldFaxStatus.trim() + "')")
    } else {
      queryString.append(" AND dist.fax_status In  ('" + RootAppConstants.FAX_STATUS_OPEN + "', '" + RootAppConstants.FAX_STATUS_ERROR + "')")
    }
    if (!includeNullQuantities) {
      queryString.append("  and nvl(zbkz.akt_menge_1, 0)+nvl(zbkz.akt_menge_2, 0)+nvl(zbkz.akt_menge_3, 0)+nvl(zbkz.akt_menge_4, 0)>0")
    }
    queryString
  } //end of getClauseForSetOrdType

  /**Set The Description for file*/

  def setDesc(fileName: String, fileExt: String, documentHolder: DocumentHolder) = {
    try {
      documentHolder.desc_=(MimeUtility.encodeText(fileName, "UTF-8", "Q") + fileExt)
    } catch {
      case e: Exception => {
        log.error("SetDescription has failed in SCGlue")
        throw e
      }
    }
  }

  /**Get The Pre Order Subject */

  def getPreOrderSubject(notifySubject: String, con: Connection): String = {
    var subject = ""
    try {
      val preOrders = PreOrdGlue.getPreOrderArticles(filterEnty.ordNoInCondition, con).sortBy(_.plannedDeliveryDate)
      if (preOrders != null && preOrders.size > 0) {
        subject = notifySubject + " " + RootApp.dateFormat.format(if (preOrders.head != null) preOrders.head.plannedDeliveryDate) + " " + "to" + " " + RootApp.dateFormat.format(if (preOrders.last != null) preOrders.last.plannedDeliveryDate)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getPreOrderSubject failed of SCGlue")
        throw sqlE
      }
      case e: Exception => {
        log.error("getPreOrderSubject failed of SCGlue")
        throw e
      }
    }
    subject
  }

  /** Send Mail with Attachment (different type of documents)*/

  def sendMailWithAttachment(documentHolder: DocumentHolder, subject: String, eMailAddress: String, toName: String, from: String, message: String, clientMessage: HashMap[String, HashMap[String, String]]): ListBuffer[String] = {
    var msgs = ListBuffer[String]()
    try {
      initMailUtility
      if (eMailAddress != null && eMailAddress.trim().length() > 0) {
        val fm = FWMessage(eMailAddress, from, subject, message, null, null, null)
        fm.addDocument(documentHolder)
        /*documentMessage.setTo(eMailAddress)
        documentMessage.from_=(from)
        documentMessage.setSubject(subject)
        documentMessage.setText(message)*/
        msgs = MailUtility.createAndSend(fm, false)
        if (msgs != null && msgs.isEmpty) clientMessage.++=(HashMap("email_successfully_send" -> HashMap("Name" -> toName, "Email" -> eMailAddress, "Subject" -> subject)))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("sendMailWithAttachment failed of SCGlue")
        throw sqlE
      }
      case e: Exception => {
        log.error("sendMailWithAttachment failed of SCGlue")
        throw e
      }
    } finally {

    }
    msgs
  } //end of sendMailWithAttachment
  /** Send Mail with Attachment (different type of documents)*/

  def sendMailWithAttachmentForAutoexp(documentHolder: DocumentHolder, subject: String, eMailAddress: String, toName: String, from: String, message: String, clientMessage: HashMap[String, HashMap[String, String]]): ListBuffer[String] = {
    var msgs = ListBuffer[String]()
    try {
      initMailUtility
      if (eMailAddress != null && eMailAddress.trim().length() > 0) {
        val fm = FWMessage(eMailAddress, from, subject, message, null, null, null)
        fm.addDocument(documentHolder)
        /*documentMessage.setTo(eMailAddress)
        documentMessage.from_=(from)
        documentMessage.setSubject(subject)
        documentMessage.setText(message)*/
        msgs = MailUtility.createAndSend(fm, false)
        if (msgs != null && msgs.isEmpty) clientMessage.++=(HashMap("email_successfully_send_Auto_exp" -> HashMap("Name" -> toName, "Email" -> eMailAddress, "Subject" -> subject)))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("sendMailWithAttachment failed of SCGlue")
        throw sqlE
      }
      case e: Exception => {
        log.error("sendMailWithAttachment failed of SCGlue")
        throw e
      }
    } finally {

    }
    msgs
  } //end of sendMailWithAttachmentForAutoexp
  
  
  
  /** Send Mail without Attachment */

  def sendMailWithOutAttachment( subject: String, eMailAddress: String, toName: String, from: String, message: String, clientMessage: HashMap[String, HashMap[String, String]]): ListBuffer[String] = {
    var msgs = ListBuffer[String]()
    try {
      initMailUtility
      if (eMailAddress != null && eMailAddress.trim().length() > 0) {
        val fm = FWMessage(eMailAddress, from, subject, message, null, null, null)
        /*documentMessage.setTo(eMailAddress)
        documentMessage.from_=(from)
        documentMessage.setSubject(subject)
        documentMessage.setText(message)*/
        msgs = MailUtility.createAndSend(fm, false)
        if (msgs != null && msgs.isEmpty) clientMessage.++=(HashMap("email_successfully_send" -> HashMap("Name" -> toName, "Email" -> eMailAddress, "Subject" -> subject)))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("sendMailWithAttachment failed of SCGlue")
        throw sqlE
      }
      case e: Exception => {
        log.error("sendMailWithAttachment failed of SCGlue")
        throw e
      }
    } finally {

    }
    msgs
  } //end of sendMailWithAttachment
  
   
  /**  Send Fax with Attachment */
  def sendFAXWithAttachment(documentHolder: DocumentHolder, subject: String, faxMailAdd: String, toName: String, from: String, message: String, clientMessage: HashMap[String, HashMap[String, String]]): ListBuffer[String] = {
    var msgs = ListBuffer[String]()
    try {
      initMailUtility
      // var faxMailAddress = faxMailAdd
      if (faxMailAdd != null && faxMailAdd.trim().length() > 0) {
        //faxMailAddress = faxMailAddress
        val fm = FWMessage(faxMailAdd, from, subject, message, null, null, null)
        fm.addDocument(documentHolder)
        /* documentMessage.setTo(faxMailAddress)
        documentMessage.from_=(from)
        documentMessage.setSubject(subject)
        documentMessage.setText(message)*/
        msgs = MailUtility.createAndSend(fm, false)
        if (msgs != null && msgs.isEmpty) clientMessage.++=(HashMap("fax_successfully_send" -> HashMap("Name" -> toName, "Email" -> faxMailAdd, "Subject" -> subject)))
      }
    } catch {
      case e: Exception =>
        log.error("sendFAXWithAttachment has failed of SCGlue")
        throw e

    }
    msgs
  }

  def initMailUtility(): Unit = {
    try {
      val mailSmtpHost = RootApp.isMailSmtpHost
      if (mailSmtpHost == null || mailSmtpHost.length() < 1 || mailSmtpHost.equalsIgnoreCase("N"))
        log.error("initMailUtility has failed of SCGlue")
      else {
        System.setProperty(EmailConstants.MAIL_SMTP_HOST, mailSmtpHost)
        MailUtility.mailService(mailSmtpHost)
      }
    } catch {
      case e: Exception =>
        log.error("initMailUtility has failedof SCGlue")
        throw e
    }
  }
  
  /*the orders are failed to export */
  
  def failedToExport(proId:String,delDate:java.util.Date,storeLfd:Int,suppNos:StringBuffer,cutOff:Int):Unit={ 
   var con:Connection=null
   var eMailAddress:String=""
   var userMailAdress = RootApp.isTestFaxUser
   var stasEmailSubject = new StringBuffer()
   var stasEmailBody= new StringBuffer()
   var emailMessages = ListBuffer[String]()
   var emailClientMessages = HashMap[String, HashMap[String, String]]()
   try{
     con = RootApp.datasource.getConnection()
       eMailAddress =getEmailIDFrmUserIDForDSD(proId:String,delDate:java.util.Date,storeLfd:Int,suppNos:StringBuffer,cutOff:Int,con: Connection)
          stasEmailSubject.append(proLoader.getKeyVal("DSDExportStatsEmailSubject"))
          stasEmailBody.append(proLoader.getKeyVal("statsEmailBody")+"\n"+"\n")
          stasEmailBody.append(proLoader.getKeyValParam("DSDExportStatsEmailBody1",proId+" "))
          stasEmailBody.append(proLoader.getKeyValParam("DSDExportStatsEmailBody2",delDate.toString+" "))
          stasEmailBody.append(proLoader.getKeyValParam("DSDExportStatsEmailBody3",storeLfd.toString+" "))
          stasEmailBody.append(proLoader.getKeyValParam("DSDExportStatsEmailBody4",suppNos.toString+" "))
          stasEmailBody.append(proLoader.getKeyValParam("DSDExportStatsEmailBody5",cutOff.toString))
          emailMessages = sendMailWithOutAttachment(stasEmailSubject.toString(), eMailAddress, "", userMailAdress, stasEmailBody.toString(), emailClientMessages)
 
   }
   catch {
      case e: Exception => {
        log.error("Error While sending the mail to the User Mail Address!" ,e)
      }
    }
   finally {    
      if (con != null) con.close()
    }
   }

  /**  Build Fax Information from List*/

    def buildFaxInfo(lb: ListBuffer[SCEntity]) = lb.foreach(ele => if (ele.supFaxCInfo != null && ele.supFaxInfo != null) ele.fax = (ele.supFaxCInfo.trim() + ele.supFaxInfo.trim()))
  
    
    /** getting all paxd suppliers list from DB*/

  def getPaxdSuppList(con: Connection) = {
    //val con = RootApp.datasource.getConnection()
    val paxdSuppList = ListBuffer[Int]()
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      log.debug("Get PaxdSuppList Qry " + paxdSupQry)
      pStmt = con.prepareStatement(paxdSupQry)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        paxdSuppList.+=(rs.getInt("paxdSup"))
      }
    } catch {
      case e: Exception => {

        log.error("getPaxdSuppList() has Failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      //if (con != null) con.close
    }
    paxdSuppList
  }
  
   /** getting all EDI suppliers list from DB*/

  def getEDISuppList(con: Connection, suppList:String) = {
    //val con = RootApp.datasource.getConnection()
    val ediSuppList = ListBuffer[Int]()
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      log.debug("Get getEDISuppList Qry " + ediSuppQuery(suppList))
      pStmt = con.prepareStatement(ediSuppQuery(suppList))
      rs = pStmt.executeQuery()
      while (rs.next()) {
        ediSuppList.+=(rs.getInt("lief_nr"))
      }
    } catch {
      case e: Exception => {

        log.error("getEDISuppList() has Failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      //if (con != null) con.close
    }
    ediSuppList
  }


  def ediSuppQuery(supp:String)={    
    """ select distinct a.lief_nr from  li_edi a 
   where   a.lief_nr in ("""+supp+""")
and sysdate between a.gueltig_ab and a.gueltig_bis
and a.natyp = '40'
and a.edi_stat = 'P' """
  }
  /** getting all VTO suppliers list from DB*/

  def getVTOSuppList(con: Connection) = {
    val vtoSuppList = HashMap[Int,(String,Int)]()
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      log.debug("Get VTOSuppList Qry " + vtoSupQry)
      pStmt = con.prepareStatement(vtoSupQry)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        vtoSuppList.+=(rs.getInt("vtoSup") -> (rs.getString("suppType"),rs.getInt("wsFlag")) )
      }
    } catch {
      case e: Exception => {
        log.error("getVTOSuppList() has Failed")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    vtoSuppList
  }

  /**getting Project name by Project Id*/
  def getProName(): String = {
    var proName = ""
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    val con = RootApp.datasource.getConnection()
    try {
      pstmt = con.prepareStatement(proNameQry)
      pstmt.setLong(1, filterEnty.projectID)
      rs = pstmt.executeQuery()
      if (rs.next()) proName = rs.getString("proName")
    } catch {
      case sqlE: SQLException => {
        log.error("getProName is failed:")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getProName is failed:")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of finally
    proName
  }
  
  def getGSTStrSuppRegNos(preOrdArt: OrderArticleEntity, suppNo: Int, sId: Int, date: Date,con: Connection):(String,String)= {
     var stmt: CallableStatement = null 
     var dcRegNo= new String()
     var suppRegNo= new String()
     try{
          stmt = con.prepareCall("{  call tx900gst.GET_BUYING_GST(?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?,?,?,?)}")
          log.debug(" setGSTExtraArtInfo: procedure  call tx900gst.GET_BUYING_GST(?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?, ?, ?, ?,?,?,?,?)} ")
          
        /* set the input values */
        stmt.setInt(1, preOrdArt.articleNumber)
        stmt.setInt(2, suppNo)
        stmt.setInt(3, sId)
        stmt.setDate(4,DateUtil.toSqlDate(date))
        
        stmt.registerOutParameter(5, java.sql.Types.INTEGER)        
        stmt.registerOutParameter(6, java.sql.Types.INTEGER)
        stmt.registerOutParameter(7, java.sql.Types.INTEGER)
        stmt.registerOutParameter(8, java.sql.Types.INTEGER)
        stmt.registerOutParameter(9, java.sql.Types.INTEGER)
        stmt.registerOutParameter(10, java.sql.Types.INTEGER)
        stmt.registerOutParameter(11, java.sql.Types.INTEGER)        
        stmt.registerOutParameter(12, java.sql.Types.INTEGER)
        stmt.registerOutParameter(13, java.sql.Types.INTEGER)
        stmt.registerOutParameter(14, java.sql.Types.INTEGER)
        stmt.registerOutParameter(15, java.sql.Types.INTEGER)
        stmt.registerOutParameter(16, java.sql.Types.INTEGER)
        stmt.registerOutParameter(17, java.sql.Types.INTEGER)
        stmt.registerOutParameter(18, java.sql.Types.INTEGER)
        stmt.registerOutParameter(19, java.sql.Types.VARCHAR)
        stmt.registerOutParameter(20, java.sql.Types.VARCHAR)
  
        /* Execute the procedure call */
        stmt.execute();
        
        dcRegNo = stmt.getString(19)
        suppRegNo = stmt.getString(20)
          
        }catch {
          case sqlE:SQLException => { 
        log.error("setGSTExtraArtInfo() failed:" ,sqlE)
         throw sqlE
          }
          case e:Exception => {
        log.error("setGSTExtraArtInfo() failed:" ,e)
         throw e
          }
        } finally {
          if (stmt != null) stmt.close()
                      
        }//end of finally
        (dcRegNo, suppRegNo)
  }

  /*
   * to set Pallet Factor value 
   * to each atricle in the report data
   * */
  def setPalFactor(preOrdArt: OrderArticleEntity, suppNo: String, con: Connection) = {
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    try {
      prst = con.prepareStatement(PAL_FAKT_QUERY)
      prst.setInt(1, preOrdArt.articleNumber)
      prst.setInt(2, preOrdArt.bundleNumber)
      prst.setInt(3, preOrdArt.variantNumber)
      prst.setInt(4, suppNo.toInt)
      rs = prst.executeQuery()
      if (rs.next()) {
        preOrdArt.setPalFactor(rs.getInt("pal_faktor").toString())
      } else {
        prst = con.prepareStatement(MMS_PAL_FAKT_QUERY)
        prst.setInt(1, preOrdArt.articleNumber)
        prst.setInt(2, preOrdArt.bundleNumber)
        rs = prst.executeQuery()
        while (rs.next()) {
          preOrdArt.setPalFactor(rs.getInt("pal_faktor").toString())
        }
      }

    } catch {
      case sqlE: SQLException => {
        log.error("load pal factor  failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("load pal factor  failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
    } //end of try
  }// end of setPalFactor
  
  
  /* UFM-789 set Order status to Notified */
   def setOrderStatus4StockOrder(newStatus: String, oldStatus: String, con: Connection, ordno:Long) {
    log.info("setOrderStatus4StockOrder called..")
    var pstmt: PreparedStatement = null
    try {
        pstmt = con.prepareStatement(updateStockOrderNotifyQuery)
        log.debug("UpdStockOrdStatus In zb_bestellung" + updateStockOrderNotifyQuery)
        pstmt.setString(1, newStatus) // new Status
        pstmt.setString(2, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setLong(3, ordno) // order id
        pstmt.executeUpdate()
      
        
    } catch {
      case sqlE: SQLException => {
        log.error("setOrderStatus4StockOrder() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("setOrderStatus4StockOrder() operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    }
  } // End of setOrderStatus4StockOrder
   
   /* UFM-789 set article status to NULL */
   def setArticleStatus4NotifiedStockOrder(con: Connection, ordno:Long) {
    log.info("setArticleStatus4NotifiedStockOrder called..")
    var pstmt: PreparedStatement = null
    try {
        pstmt = con.prepareStatement(updateArticleStats4StockOrderNotifyQuery)
        log.debug("updating artickle status for Notified Orders In ZB_LIEF_BESTELLUNG" + updateArticleStats4StockOrderNotifyQuery)          
    
        pstmt.setString(1, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setLong(2, ordno) // order id
        pstmt.executeUpdate()
        /* updating old deliver day to NULL , if Notified order have old Deliver day */
       setoldDeliveryDay4NotifiedStockOrder(con,ordno)
        
    } catch {
      case sqlE: SQLException => {
        log.error("setArticleStatus4NotifiedStockOrder() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("setArticleStatus4NotifiedStockOrder() operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    }
  } // End of setArticleStatus4NotifiedStockOrder
   
   
     def setoldDeliveryDay4NotifiedStockOrder(con: Connection, ordno:Long) {
    log.info("setoldDelDay4NotifiedStockOrder called..")
    var pstmt: PreparedStatement = null
    try {
        pstmt = con.prepareStatement(updateoldDelDay4StockOrderNotifyQuery)
        log.debug("updating old delivery day for Notified Orders In ZB_BESTELLUNG" + updateoldDelDay4StockOrderNotifyQuery)          
        
        pstmt.setString(1, UFMUtils.trim(filterEnty.userID, 12))
        pstmt.setLong(2, ordno) // order id
        pstmt.executeUpdate()
      
        
    } catch {
      case sqlE: SQLException => {
        log.error("setoldDeliveryDay4NotifiedStockOrder() SQL operation is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("setoldDeliveryDay4NotifiedStockOrder() operation is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close
    }
  } // End of setDelArticleStatus4NotifiedStockOrder
 
  val PAL_FAKT_QUERY = "select pal_faktor from zb_palfaktor where art_nr =?  and gebi_nr = ? and var = ? and lief_nr = ?"
  val MMS_PAL_FAKT_QUERY = """
                    select inh_vk_pal as pal_faktor from ma_gebi_ww_dat 
                        where art_nr = ? 
                        and gebi_nr = ?
                        and (sysdate) BETWEEN gueltig_ab AND gueltig_bis
    """
  
  val dcHierLfdQury = "select hier_lfd_dc from LI_HIER_KOND_PFL_REST_DAT  where lief_nr=?"
  
  val sidQuery = "select bkz from rt_bkz2 where hier_lfd=?"
  
  val proNameQry = """  select projekt_name proName from zb_projekte_xd where projekt_xd_id = ?  """

  val supInfoQry = """
		  			SELECT DISTINCT
		  				lief.komm_partner_email as supEmail,
		  				lief.lief_match_name as supName,
		  				lief.komm_partner_vorwahl_fax as supFaxCode,
		  				lief.komm_partner_fax as supFax,
		  				lief.edi_kz as supEdi,
		  				lief.lief_nr as supNo,
		  				lief.adress_strasse as addressStreet,
		  				lief.adress_haus_nr as houseNumber,
		  				lief.adress_plz_str as postalCode,
		  				lief.adress_ort as city,
		  				lager.lager_sid as dcNo, 
		  				null as ordNo,
		  				null as supComment
		  			FROM
		  				zb_lieferant_view lief,
		  				zb_laeger lager
		  			WHERE
		  				lief.lief_nr = ?
		  				AND TRUNC(sysdate+1) BETWEEN lief.adress_gueltig_ab AND lief.adress_gueltig_bis
		  				AND TRUNC(sysdate+1) BETWEEN lief.komm_partner_gueltig_ab AND lief.komm_partner_gueltig_bis
		  				AND TRUNC(sysdate+1) BETWEEN lief.lm8_gueltig_ab AND lief.lm8_gueltig_bis
		  				AND lager.lief_nr = lief.lief_nr
		  		   """
  
   val supInfoQry4Extra = """
            SELECT DISTINCT
              null as supEmail,
              lief.lief_match_name as supName,
              null as supFaxCode,
              null as supFax,
              lief.edi_kz as supEdi,
              lief.lief_nr as supNo,
              null as addressStreet,
              null as houseNumber,
              null as postalCode,
              null as city,
              lager.lager_sid as dcNo, 
              null as ordNo,
              null as supComment
            FROM
              zb_lieferant_view lief,
              zb_laeger lager
            WHERE
              lief.lief_nr = ?
              AND lager.lief_nr = lief.lief_nr
             """

  val dsdOrdQry = """
		  				SELECT DISTINCT
				 			lief.komm_partner_email as supEmail,
				 			lief.lief_match_name as supName,
				 			lief.komm_partner_vorwahl_fax as supFaxCode,
				 			lief.komm_partner_fax as supFax,
				 			lief.edi_kz as supEdi,
				 			lief.lief_nr as supNo,
  							lief.adress_strasse as addressStreet,
				 			lief.adress_haus_nr as houseNumber,
				 			lief.adress_plz_str as postalCode,
				 			lief.adress_ort as city,
		  					null as dcNo, 
		  					null as ordNo,
		  					null as supComment
				 			 
				 		FROM 
				 		zb_lieferant_view lief
				 		WHERE
		    	 		TRUNC(sysdate+1) BETWEEN lief.adress_gueltig_ab AND lief.adress_gueltig_bis
		    	 		AND TRUNC(sysdate+1) BETWEEN lief.komm_partner_gueltig_ab AND lief.komm_partner_gueltig_bis
		    	 		AND TRUNC(sysdate+1) BETWEEN lief.lm8_gueltig_ab AND lief.lm8_gueltig_bis  
		    	 		AND lief.lief_nr = ?
				 		ORDER BY lief.lief_nr
		  		  """
  
  val dsdOrdQry4Extra="""
     
 SELECT DISTINCT       
              lief.lief_nr as supNo       
            FROM 
            zb_lieferant_view lief
            WHERE
              1=1
              AND lief.lief_nr = ?
              ORDER BY lief.lief_nr
            
    """
  def getdsdOrdQryForAutoExp(suppNrs: String): String = {
  val dsdOrdQryForAutoExp = """
              SELECT DISTINCT
              lief.komm_partner_email as supEmail,
              lief.lief_match_name as supName,
              lief.komm_partner_vorwahl_fax as supFaxCode,
              lief.komm_partner_fax as supFax,
              lief.edi_kz as supEdi,
              lief.lief_nr as supNo,
                lief.adress_strasse as addressStreet,
              lief.adress_haus_nr as houseNumber,
              lief.adress_plz_str as postalCode,
              lief.adress_ort as city,
                null as dcNo, 
                null as ordNo,
                null as supComment
               
            FROM 
            zb_lieferant_view lief
            WHERE
              TRUNC(sysdate+1) BETWEEN lief.adress_gueltig_ab AND lief.adress_gueltig_bis
              AND TRUNC(sysdate+1) BETWEEN lief.komm_partner_gueltig_ab AND lief.komm_partner_gueltig_bis
              AND TRUNC(sysdate+1) BETWEEN lief.lm8_gueltig_ab AND lief.lm8_gueltig_bis  
              AND lief.lief_nr in (""" + suppNrs + """)
            ORDER BY lief.lief_nr
            """
              dsdOrdQryForAutoExp
  }
  
  
  def getdsdOrdQryForAutoExp4Extra(suppNrs: String): String = {
  val dsdOrdQryForAutoExp = """
              SELECT DISTINCT
              null as supEmail,
              lief.lief_match_name as supName,
              null as supFaxCode,
              null as supFax,
              lief.edi_kz as supEdi,
              lief.lief_nr as supNo,
              null as addressStreet,
              null as houseNumber,
              null as postalCode,
              null as city,
              null as dcNo, 
              null as ordNo,
              null as supComment
               
            FROM 
            zb_lieferant_view lief
            WHERE
              1=1
              AND lief.lief_nr in (""" + suppNrs + """)
            ORDER BY lief.lief_nr
            """
              dsdOrdQryForAutoExp
  }
  
  /*def getdsdOrdQrySubDcForDsdAutoExp(suppNrs: String): String = {  
  val dsdOrdQrySubDcForAutoExp = """
    SELECT W01.strasse addressStreet, 
           W01.haus_nr houseNumber, 
           W01.plz_str postalCode,
           W01.ort city,w01.adr_sl, 
           (select area_desc from rt_area rt where 1=1 and W01.bul = rt.bul_id and W01.area = rt.area_id 
           and trunc(sysdate) between rt.gueltig_ab and rt.gueltig_bis and rownum = 1) area_desc
    FROM bd_adressen W01 WHERE 1=1
        AND TRUNC(sysdate +1) BETWEEN W01.gueltig_ab AND W01.gueltig_bis
        AND W01.adr_sl   IN
            (SELECT w11_adr_sl
            FROM li_lager
            WHERE lief_nr in (""" + suppNrs + """)
            AND rownum    = 1
            AND lag_nr   IN
              (SELECT CASE WHEN EXISTS
                    (SELECT lag_nr 
                    FROM li_lager_lts_bkz
                    WHERE lief_nr in (""" + suppNrs + """)  -- supplier number
                    AND hier_lfd  = ?
                    AND TRUNC(sysdate) BETWEEN gueltig_ab AND gueltig_bis
                    )
                  THEN
                    (SELECT distinct ( lag_nr )
                    FROM li_lager_lts_bkz
                    WHERE lief_nr in (""" + suppNrs + """)
                    AND hier_lfd  = ?
                    AND TRUNC(sysdate) BETWEEN gueltig_ab AND gueltig_bis
                    )
                  ELSE 1
                END AS lag_nr
              FROM dual
             )
            )

 """
  dsdOrdQrySubDc
  }*/
  val dsdOrdQrySubDc = """
    SELECT W01.strasse addressStreet, 
           W01.haus_nr houseNumber, 
           W01.plz_str postalCode,
           W01.ort city,w01.adr_sl, 
           (select area_desc from rt_area rt where 1=1 and W01.bul = rt.bul_id and W01.area = rt.area_id 
           and trunc(sysdate) between rt.gueltig_ab and rt.gueltig_bis and rownum = 1) area_desc
    FROM bd_adressen W01 WHERE 1=1
        AND TRUNC(sysdate +1) BETWEEN W01.gueltig_ab AND W01.gueltig_bis
        AND W01.adr_sl   IN
            (SELECT w11_adr_sl
            FROM li_lager
            WHERE lief_nr =  ?
            AND rownum    = 1
            AND lag_nr   IN
              (SELECT CASE WHEN EXISTS
                    (SELECT lag_nr 
                    FROM li_lager_lts_bkz
                    WHERE lief_nr = ?  -- supplier number
                    AND hier_lfd  = ?
                    AND TRUNC(sysdate) BETWEEN gueltig_ab AND gueltig_bis
                    )
                  THEN
                    (SELECT distinct ( lag_nr )
                    FROM li_lager_lts_bkz
                    WHERE lief_nr = ? 
                    AND hier_lfd  = ?
                    AND TRUNC(sysdate) BETWEEN gueltig_ab AND gueltig_bis
                    )
                  ELSE 1
                END AS lag_nr
              FROM dual
             )
            )

 """
 
  
  val dsdOrdQryReqComment = """
    							SELECT DISTINCT
				 					lief.komm_partner_email as supEmail,
				 					lief.lief_match_name as supName,
				 					lief.komm_partner_vorwahl_fax as supFaxCode,
				 					lief.komm_partner_fax as supFax,
				 					lief.edi_kz as supEdi,
				 					lief.lief_nr as supNo,
				 					lief.adress_strasse as addressStreet,
				 					lief.adress_haus_nr as houseNumber,
				 					lief.adress_plz_str as postalCode,
				 					lief.adress_ort as city,
    								dsd.kommentar as supComment,
    								dsd.bestell_nr as ordNo,
		    						null as dcNo
         						FROM
				 				zb_lieferant_view lief
    							, zb_bestellung dsd
		    	
  								WHERE
		    	 				TRUNC(sysdate+1) BETWEEN lief.adress_gueltig_ab AND lief.adress_gueltig_bis
		    	 				AND TRUNC(sysdate+1) BETWEEN lief.komm_partner_gueltig_ab AND lief.komm_partner_gueltig_bis
		    	 				AND TRUNC(sysdate+1) BETWEEN lief.lm8_gueltig_ab AND lief.lm8_gueltig_bis
		    	 				AND dsd.bestell_typ = 'DSD'
		    	 				AND lief.lief_nr = dsd.lief_nr		    	
			    	 			AND dsd.lief_nr = ?
			    	 			AND dsd.bestell_nr IN (""" + filterEnty.ordNoInCondition + """)    
    
		    	 				ORDER BY lief.lief_nr
    			  			"""
                  
  val  dsdOrdQryReqComment4Extra="""
    SELECT DISTINCT    
                  dsd.lief_nr as supNo      
                    FROM
                   zb_bestellung dsd
                  WHERE
                1=1
                  AND dsd.bestell_typ = 'DSD'
                 
                AND dsd.bestell_nr IN (""" + filterEnty.ordNoInCondition + """)    
    
                  """
    val supNameQuery="""
      SELECT distinct match_name as supName FROM LI_LIEFERANT where lief_nr = ?
      """
               

  val preOrdQryHead = """
    				SELECT DISTINCT
						lief.komm_partner_email as supEmail,
						lief.lief_match_name as supName,
						lief.komm_partner_vorwahl_fax as supFaxCode,
						lief.komm_partner_fax as supFax,
						lief.edi_kz as supEdi,
						lief.lief_nr as supNo,
						lief.adress_strasse as addressStreet,
						lief.adress_haus_nr as houseNumber,
						lief.adress_plz_str as postalCode,
						lief.adress_ort as city,
    					null as dcNo,
    			  """
val preOrdQryHead4Extra="""
  
    SELECT DISTINCT         
            stoc.lief_nr as supNo
  """

val  preOrdQryHeadReq4Extra="""
   SELECT DISTINCT         
            lief.lief_nr as supNo
   """
  val preOrd = """
    			null as supComment,
    			null as ordNo
    			FROM	
    		    zb_lieferant_view lief
  				WHERE
					TRUNC(sysdate+1) BETWEEN lief.adress_gueltig_ab AND lief.adress_gueltig_bis
					AND TRUNC(sysdate+1) BETWEEN lief.komm_partner_gueltig_ab AND lief.komm_partner_gueltig_bis
					AND TRUNC(sysdate+1) BETWEEN lief.lm8_gueltig_ab AND lief.lm8_gueltig_bis
    				
    		   """
  val preOrd4Extra = """
          
          FROM  
            zb_lieferant_view lief
          WHERE
          1=1
            
           """

  val preOrdreq = """
    				  stoc.kommentar as supComment ,
    				  stoc.bestell_nr as ordNo 
  					FROM
						zb_lieferant_view lief
					  , zb_bestellung stoc
					  , zb_lief_bestellung zlb
  					WHERE
						TRUNC(sysdate+1) BETWEEN lief.adress_gueltig_ab AND lief.adress_gueltig_bis
						AND TRUNC(sysdate+1) BETWEEN lief.komm_partner_gueltig_ab AND lief.komm_partner_gueltig_bis
						AND TRUNC(sysdate+1) BETWEEN lief.lm8_gueltig_ab AND lief.lm8_gueltig_bis
						AND stoc.bestell_typ = 'STOC'
    		      """
  val preOrdreq4Extra = """
              
            FROM
            zb_bestellung stoc
            , zb_lief_bestellung zlb
            WHERE
            1=1
            AND stoc.bestell_typ = 'STOC'
              """

  val preOrdUpdMid = """
    					FROM
						zb_lieferant_view lief,
						zb_bestellung stoc,
						zb_lief_bestellung zlb,
						zb_projekte_vl_xd proj_vl,
						zb_vl vl,
						zb_projekte_xd proj,
						zb_eksg_xd eksg
  						WHERE
							stoc.projekt_vl_xd_id = proj_vl.projekt_vl_xd_id
							AND vl.vl_id = proj_vl.vl_id
							AND proj.projekt_xd_id = proj_vl.projekt_xd_id
							AND proj.eksg_xd_id = eksg.eksg_xd_id
							AND stoc.tid = zlb.tid
							AND stoc.bestell_typ = 'STOC'
							AND stoc.lief_nr = lief.lief_nr
    				 """
  
  val preOrdUpMid4Extra="""
      
            
            FROM
        
            zb_bestellung stoc,
            zb_lief_bestellung zlb,
            zb_projekte_vl_xd proj_vl,
            zb_vl vl,
            zb_projekte_xd proj,
            zb_eksg_xd eksg
              WHERE
              stoc.projekt_vl_xd_id = proj_vl.projekt_vl_xd_id
              AND vl.vl_id = proj_vl.vl_id
              AND proj.projekt_xd_id = proj_vl.projekt_xd_id
              AND proj.eksg_xd_id = eksg.eksg_xd_id
              AND stoc.tid = zlb.tid
              AND stoc.bestell_typ = 'STOC'
    
    """
  def preOrdTailUpdt = {
    val preOrdTailUpdt = if (filterEnty.isResendOnly) """  AND (zlb.bestell_menge >= 0 
    				  AND stoc.bestell_status IN ('EXP','DEL','PRE_DEL') 
    					AND stoc.bestell_nr IN (""" + filterEnty.ordNoInCondition + """))
               """
    else """ 
    	  				AND ((zlb.bestell_menge >= 0 AND zlb.artikel_status = 'QU_UPD')
						OR (zlb.bestell_menge > 0 AND zlb.artikel_status = 'PR_UPD')
						OR (zlb.bestell_menge > 0 AND zlb.artikel_status = 'PR_QU_UPD')
						OR (zlb.bestell_menge > 0 AND zlb.artikel_status = 'ADD')
						OR (zlb.artikel_status = 'PRE_DEL')
						OR (stoc.bestell_status IN ('DAT_UPD'))
						OR (zlb.bestell_menge >=0 AND zlb.artikel_status = 'NOTIFY')
						OR (zlb.bestell_menge >= 0 AND zlb.artikel_status IS NULL))
						AND stoc.bestell_status IN ('EXP','PRE_DEL', 'DAT_UPD','NOTIFIED')
						
            """ +
      (if (filterEnty.ordNoInCondition != null && !filterEnty.ordNoInCondition.isEmpty())

        """ 
       And stoc.bestell_nr in (""" + filterEnty.ordNoInCondition + """)
       """
      else """""")
    
    preOrdTailUpdt.concat("""			    
    		  			AND eksg.eksg = '""" + filterEnty.puar + """' 
 						AND vl.hier_lfd = '""" + filterEnty.slHierNo + """'
						AND TRUNC(sysdate+1) BETWEEN lief.adress_gueltig_ab AND lief.adress_gueltig_bis
						AND TRUNC(sysdate+1) BETWEEN lief.komm_partner_gueltig_ab AND lief.komm_partner_gueltig_bis
						AND TRUNC(sysdate+1) BETWEEN lief.lm8_gueltig_ab AND lief.lm8_gueltig_bis
						ORDER BY lief.lief_nr
    		  			""")
  }

  def preOrdTailUpdt4Extra = {
    val preOrdTailUpdt = if (filterEnty.isResendOnly) """  AND (zlb.bestell_menge >= 0 
              AND stoc.bestell_status IN ('EXP','DEL','PRE_DEL')
              AND stoc.bestell_nr IN (""" + filterEnty.ordNoInCondition + """))
               """
    else """ 
                AND ((zlb.bestell_menge >= 0 AND zlb.artikel_status = 'QU_UPD')
            OR (zlb.bestell_menge > 0 AND zlb.artikel_status = 'PR_UPD')
            OR (zlb.bestell_menge > 0 AND zlb.artikel_status = 'PR_QU_UPD')
            OR (zlb.bestell_menge > 0 AND zlb.artikel_status = 'ADD')
            OR (zlb.artikel_status = 'PRE_DEL')
            OR (stoc.bestell_status IN ('DAT_UPD'))
            OR (zlb.bestell_menge >= 0 AND zlb.artikel_status = 'NOTIFY')
            OR (zlb.bestell_menge >= 0 AND zlb.artikel_status IS NULL))
            AND stoc.bestell_status IN ('EXP','PRE_DEL', 'DAT_UPD','NOTIFIED')
            """ + (if (filterEnty.ordNoInCondition != null && !filterEnty.ordNoInCondition.isEmpty())

        """ 
       And stoc.bestell_nr in (""" + filterEnty.ordNoInCondition + """)
       """
      else """""")

    preOrdTailUpdt.concat("""         
                AND eksg.eksg = '""" + filterEnty.puar + """' 
            AND vl.hier_lfd = '""" + filterEnty.slHierNo + """'
            ORDER BY stoc.lief_nr
                """)
  }
  val rushBbxdOrdHead = """
      					SELECT DISTINCT
							lief.komm_partner_email as supEmail,
							lief.lief_match_name as supName,
							lief.komm_partner_vorwahl_fax as supFaxCode,
							lief.komm_partner_fax as supFax,
							lief.edi_kz as supEdi,
							lief.lief_nr as supNo,
							lief.adress_strasse as addressStreet,
							lief.adress_haus_nr as houseNumber,
							lief.adress_plz_str as postalCode,
							lief.adress_ort as city,
							stoc.kommentar as supComment,
							stoc.bestell_nr as ordNo,
    						null as dcNo
  						FROM
							zb_lieferant_view lief,
							zb_bestellung dist,
							zb_bestellung stoc, 
							zb_bkz_verteilung zbv, 
							zb_projekte_xd proj,
							zb_eksg_xd eksg
    
      				   """
  
  val rushBbxdOrdHead4Extra="""
  
        SELECT DISTINCT
       
       stoc.lief_nr as supNo
        
  FROM 
       zb_bestellung dist,
       zb_bestellung stoc, 
       zb_bkz_verteilung zbv, 
       zb_projekte_xd proj,
       zb_eksg_xd eksg

    """

  val rushBbxdOrdQryOne = """
    					WHERE
							dist.tid = zbv.tid
							AND stoc.tid(+) = zbv.tid_lief
							AND stoc.projekt_xd_id = proj.projekt_xd_id
							AND proj.eksg_xd_id = eksg.eksg_xd_id
    				   """

  val rushBbxdOrdQryTwo = """
    						AND lief.lief_nr = stoc.lief_nr
							AND TRUNC(sysdate+1) BETWEEN lief.adress_gueltig_ab AND lief.adress_gueltig_bis
							AND TRUNC(sysdate+1) BETWEEN lief.komm_partner_gueltig_ab AND lief.komm_partner_gueltig_bis
							AND TRUNC(sysdate+1) BETWEEN lief.lm8_gueltig_ab AND lief.lm8_gueltig_bis
							
    					"""
  
  val rushBbxdOrdQryTwo4Extra = """
                AND lief.lief_nr = stoc.lief_nr
              """
  val rushBbxdOrdTail = """
    						AND stoc.bestell_status IN ('NEW','NOTIFIED')
							AND (zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) > 0
						ORDER BY lief.lief_nr
    					"""
val rushBbxdOrdTail4Extra="""
   AND stoc.bestell_status IN ('NEW','NOTIFIED')
   AND (zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) > 0
ORDER BY stoc.lief_nr"""

  val rushBbxdUpdt = """
    					,zb_projekte_vl_xd proj_vl
						,zb_vl vl
    				 """
val qry4InSupplierMoq = """ 
    select moq from zb_avg_supplier_moq where
    1=1
    and art_nr = ?
    and var =?
    and gebi_nr= ?
    and LIEF_NR =?
    """
  /**
   * Query to fetch BBXD, RUSH Order data for selected PAXD Supplier
   */
  //temporarily passed parameters (these should be retrieved from the entity)

  def getBBXDRUSHOrdDataForSelPAXDSuplrQry(ordType: Int, suplrNumb: Long, selProjID: Long, ordDate: Date,
    delDate: Date, ordCycle: Long, slHierLfd: Long, country: String, puar: Int, dcNumb: Long) = {

    var params = ""
    (ordCycle == 0 || (ordCycle != 0 && ordCycle.intValue() == 3)) match {
      case true => params.+=(" AND (bbxd_order_store.erste_zweite_lief_kz = 1 OR bbxd_order_store.erste_zweite_lief_kz = 2) ")
      case false => params.+=(" AND bbxd_order_store.erste_zweite_lief_kz = ? ")
    }
    if (selProjID != 0)
      params.+=(" AND bbxd_order_supplier.projekt_xd_id = ? ")
    if (delDate != null)
      params.+=(" AND bbxd_order_supplier.liefer_dat = ? ")
    if (puar != 0)
      params.+=(" AND eksg.eksg = ? ")
    if (dcNumb != 0)
      params.+=(" AND bbxd_order_store.lager_lief_nr = ? ")

    """SELECT DISTINCT
		 bbxd_order_store.lager_lief_nr,
		 bbxd_order_supplier.bestell_nr,
		 bbxd_store_distribution_art.subsys_art_nr,
		 bbxd_store_distribution_art.art_nr,
		 bbxd_store_distribution_art.var,
		 bbxd_store_distribution_art.gebi_nr,
		 SUM(bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4),
		 (SELECT MAX(bbxd_order_supplier_art.ek_preis_eur) FROM zb_lief_bestellung bbxd_order_supplier_art
		 WHERE bbxd_order_supplier_art.tid = bbxd_store_distribution_art.tid_lief
		 AND bbxd_order_supplier_art.projektartikel_xd_id = bbxd_store_distribution_art.projektartikel_xd_id) AS price,
		 bbxd_order_store.hier_lfd,
		 store.bname,
		 bbxd_store_distribution_art.miab_menge,
		 bbxd_store_distribution_art.vielfach_kz,
		 store.bkz
		 FROM
		 zb_bestellung bbxd_order_store,
		 zb_bestellung bbxd_order_supplier, 
		 zb_bkz_verteilung bbxd_store_distribution_art,
		 zb_rt_bkz2_view store,
		 zb_projekte_xd proj,
		 zb_eksg_xd eksg
		 WHERE
		 bbxd_order_store.tid = bbxd_store_distribution_art.tid
		 AND bbxd_order_supplier.tid(+) = bbxd_store_distribution_art.tid_lief
		 AND store.hier_lfd = bbxd_order_store.hier_lfd
		 AND TRUNC(sysdate) BETWEEN store.gueltig_ab AND store.gueltig_bis
		 AND bbxd_order_supplier.projekt_xd_id = proj.projekt_xd_id
		 AND proj.eksg_xd_id = eksg.eksg_xd_id
		 AND bbxd_order_store.bestell_dat = ? 
      
      	""".concat(params).concat("""
    	
    	 AND bbxd_order_supplier.lief_nr = ? 
    	 AND (bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0
    	 AND bbxd_order_supplier.bestell_typ = ? 
    	 AND bbxd_order_store.bestell_typ = ? 
    	 AND bbxd_store_distribution_art.status_export_store = ?
    	 AND bbxd_store_distribution_art.status_export_mdls = ?
    	 GROUP BY bbxd_store_distribution_art.projektartikel_xd_id, bbxd_order_store.lager_lief_nr, bbxd_order_supplier.bestell_nr, bbxd_store_distribution_art.subsys_art_nr, bbxd_store_distribution_art.art_nr,
    	 bbxd_store_distribution_art.var, bbxd_store_distribution_art.gebi_nr, bbxd_store_distribution_art.tid_lief, bbxd_order_store.hier_lfd, store.bname, bbxd_store_distribution_art.miab_menge, bbxd_store_distribution_art.vielfach_kz, store.bkz
    	 ORDER BY bbxd_order_supplier.bestell_nr, bbxd_order_store.lager_lief_nr
      	    """)

  }

  /**
   * Query to fetch BBXD, RUSH Order data for selected Supplier
   */

  //temporarily passed parameters (these should be retrieved from the entity)

  def getBBXDRUSHOrdDataForSelSuplrQry(ordType: Int, suplrNumb: Long, selProjID: Long, ordDate: Date,
    delDate: Date, ordCycle: Long, slHierLfd: Long, country: String, puar: Int, dcNumb: Long, ordNumbsInCond: String) = {

    var params = ""
    (ordCycle == 0 || (ordCycle != 0 && ordCycle.intValue() == 3)) match {
      case true => params.+=(" AND (bbxd_order_store.erste_zweite_lief_kz = 1 OR bbxd_order_store.erste_zweite_lief_kz = 2) ")
      case false => params.+=(" AND bbxd_order_store.erste_zweite_lief_kz = ? ")
    }
    if (selProjID != 0)
      params.+=(" AND bbxd_order_supplier.projekt_xd_id = ? ")
    if (delDate != null)
      params.+=(" AND bbxd_order_supplier.liefer_dat = ? ")
    if (puar != 0)
      params.+=(" AND eksg.eksg = ? ")
    if (dcNumb != 0)
      params.+=(" AND bbxd_order_store.lager_lief_nr = ? ")

    if (ordNumbsInCond != null && ordNumbsInCond.trim().compareTo("") != 0) {
      params.+=(" AND bbxd_order_supplier.bestell_nr IN ( " + ordNumbsInCond + " )")
    }

    """SELECT DISTINCT
		 bbxd_order_store.lager_lief_nr,
		 bbxd_order_supplier.bestell_nr,
		 bbxd_store_distribution_art.art_nr,
		 bbxd_store_distribution_art.var,
		 bbxd_store_distribution_art.gebi_nr,
		 SUM(bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4),
		 (SELECT MAX(bbxd_order_supplier_art.ek_preis_eur) FROM zb_lief_bestellung bbxd_order_supplier_art
		 WHERE bbxd_order_supplier_art.tid = bbxd_store_distribution_art.tid_lief
		 AND bbxd_order_supplier_art.projektartikel_xd_id = bbxd_store_distribution_art.projektartikel_xd_id) AS price
		 FROM
		 zb_bestellung bbxd_order_store,
		 zb_bestellung bbxd_order_supplier, 
		 zb_bkz_verteilung bbxd_store_distribution_art, 
		 zb_projekte_xd proj,
		 zb_eksg_xd eksg
		 WHERE
		 bbxd_order_store.tid = bbxd_store_distribution_art.tid
		 AND bbxd_order_supplier.tid(+) = bbxd_store_distribution_art.tid_lief
		 AND bbxd_order_supplier.projekt_xd_id = proj.projekt_xd_id
		 AND proj.eksg_xd_id = eksg.eksg_xd_id
		 AND bbxd_order_store.bestell_dat = ?
      
      """.concat(params).concat("""
		
    	 AND bbxd_order_supplier.lief_nr = ?
    	 AND (bbxd_store_distribution_art.akt_menge_1 + bbxd_store_distribution_art.akt_menge_2 + bbxd_store_distribution_art.akt_menge_3 + bbxd_store_distribution_art.akt_menge_4) > 0
    	 AND bbxd_order_supplier.bestell_typ = ?
    	 AND bbxd_order_store.bestell_typ = ?
    	 AND bbxd_store_distribution_art.status_export_store = ?
    	 AND bbxd_store_distribution_art.status_export_mdls = ?
    	 GROUP BY bbxd_store_distribution_art.projektartikel_xd_id, bbxd_order_store.lager_lief_nr, bbxd_order_supplier.bestell_nr, bbxd_store_distribution_art.art_nr, bbxd_store_distribution_art.var, bbxd_store_distribution_art.gebi_nr, bbxd_store_distribution_art.tid_lief
    	 ORDER BY bbxd_order_supplier.bestell_nr, bbxd_order_store.lager_lief_nr
          """)
  }

  /**Get NBP on Orders For Suppliers Query*/

  def getNBPOnOrdsForSuplrsQry(dbLink: String, suplrNo: Long, slHierNumb: Long, ordDate: Date) = {

    var params = ""
    /*if (dbLink != null && "".compareTo(dbLink) != 0)
      params.+=(" dbLink")*/
    if (ordDate != null)
      params.+=(" AND TRUNC(?) BETWEEN best.gueltig_ab AND best.gueltig_bis")
    if (slHierNumb != 0)
      params.+=(" AND best.hier_lfd IN (0, ?)")
    if (suplrNo != 0)
      params.+=(" AND best.lief_nr IN (?)")
    """SELECT DISTINCT lief_nr, NVL(druck_reke_vl, druck_reke_vl0) druck_reke 
				 FROM (
				 SELECT best.lief_nr, best.hier_lfd, NVL(best.druck_reke, 0) druck_reke_vl0, 
		    	 	LEAD (NVL(best.druck_reke, 0), 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) druck_reke_vl,
		    	 	LAG (best.hier_lfd, 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) previous_vl,
		    	 	LEAD (best.hier_lfd, 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) next_vl
		    	 FROM li_bestell --dbLink
         best WHERE
    		  	 1=1
    		  	 AND best.lts_nr = 1
		    	""".concat(params).concat(
      """ 
		    	 ) best2
		    	 WHERE (best2.hier_lfd = 0 OR best2.hier_lfd = """) + slHierNumb + """)
		    	 AND previous_vl IS NULL
		    	 ORDER BY lief_nr
	  """
  }

  /**Get DataBase Link MDQuery*/

  def getDbLinkMDQuery(slHierNumb: Long, ordDate: Date) = {
    var params = ""
    if (slHierNumb != 0 && ordDate != null)
      params.+=(" AND vl.hier_lfd = ? AND TRUNC(?) BETWEEN vl.gueltig_ab AND vl.gueltig_bis ")

    """SELECT zb010k01.get_dblink_md( 
					(SELECT vl.vl from rt_vl2 vl 
					 WHERE 1=1 """.concat(params).concat(""") 
				) db_link FROM dual
	  	""")
  }

  val saveOrderQuery = """
   						UPDATE ZB_BESTELLUNG SET KOMMENTAR = ?  
   						WHERE 1=1
    					AND BESTELL_NR IN  (?)
   
   					   """

  val paxdOrdNoHead = """
     					SELECT DISTINCT stoc.bestell_nr
						FROM
		 				zb_bestellung dist,
		 				zb_bestellung stoc,
	   					zb_bkz_verteilung zbv
  						WHERE
		 				dist.tid = zbv.tid
		 				AND stoc.tid(+) = zbv.tid_lief
		 				AND dist.bestell_dat = ?
     					AND stoc.liefer_dat = ?
    
    				  """

  val paxdOrdNoTail = """
       					AND stoc.projekt_xd_id = ?
     					AND stoc.lief_nr = ?
     					AND (zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) > 0
     					ORDER BY stoc.bestell_nr
    
       				  """

  /**
   * gets email id of the user with username passed as an arguement
   */

  def getEmailIDFrmUserID = {
    var rsEmailId: java.sql.ResultSet = null
    var pstmt: java.sql.PreparedStatement = null
    var userMailAddress = filterEnty.userID
    val con = RootApp.datasource.getConnection
    try {
      pstmt = con.prepareStatement(getEmailIDFrmUserIDQry())
      pstmt.setString(1, filterEnty.userID)
      rsEmailId = pstmt.executeQuery()
      log.debug("Get Email ID for given user Query:\n" + getEmailIDFrmUserIDQry())
      if (rsEmailId != null && rsEmailId.next()) userMailAddress = rsEmailId.getString(1)
    } catch {
      case e: Exception => {
        log.error("Error While Retriving the User Mail Address!" ,e)
      }
    } finally {
      if (rsEmailId != null) rsEmailId.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    userMailAddress
  }
  
  
    /**
   * gets email id of the puar with puar passed as an arguement
   */

  def getEmailForPuarID() = {
    var rs: java.sql.ResultSet = null
    var pstmt: java.sql.PreparedStatement = null
    var userMailAddress :String= ""
   val con = RootApp.datasource.getConnection
    try {
      pstmt = con.prepareStatement(qryGetEmailForPuarID)
      pstmt.setInt(1, filterEnty.puar)
      rs = pstmt.executeQuery()
      log.debug("Get Email ID for given Puar:\n" + qryGetEmailForPuarID)
    while(rs.next())
      {
      userMailAddress = rs.getString(1)
      }
      
      if(userMailAddress != null && userMailAddress.contains(';'))
          {
       userMailAddress=  userMailAddress.split(";").head
          }
    } catch {
      case e: Exception => {
        log.error("Error While Retriving the Email For PuarID!" ,e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    userMailAddress
  }
  
  
  
  def getEmailIDFrmUserIDForDSD(proId:String,delDate:java.util.Date,storeLfd:Int,suppNos:StringBuffer,cutOff:Int,con: Connection):String= {
    var resultSet: java.sql.ResultSet = null
    var pstmt: java.sql.PreparedStatement = null
    var userMailAddress :String = ""
    try{
      pstmt = con.prepareStatement(getEmail(suppNos))
      pstmt.setLong(1, proId.toLong)
      pstmt.setDate(2, DateUtil.toSqlDate(delDate))
      pstmt.setInt(3,storeLfd)
      pstmt.setInt(4,cutOff)
      resultSet = pstmt.executeQuery()
      log.debug("Get Email ID for given user Query:\n" + getEmail(suppNos))
      if (resultSet != null && resultSet.next()){
        userMailAddress=resultSet.getString("EMAIL")
      }
    } catch {
      case e: Exception => {
        log.error("Error While Retriving the User Mail Address!" ,e)
      }
    } finally {
      if (resultSet != null) resultSet.close()
      if (pstmt != null) pstmt.close()
    }
   userMailAddress
  }
 
  def getEmail(suppNos:StringBuffer)={
  """
   select bestell_nr as OrdNo, kommentar as Email FROM ZB_BESTELLUNG where PROJEKT_XD_ID=? and liefer_dat=? and hier_lfd=?  and erste_zweite_lief_kz=? and lief_nr in ("""+suppNos+""") 
  """
   }
  def getEmailIDFrmUserIDQry() = {
    """SELECT email FROM C20_PERSONNEL p, C20_USERS u, c20_user_functions a
	    	 WHERE p.PERSONAL_ID = u.PSL_PERSONAL_ID
	    	 AND a.usr_user_id = u.user_id
	    	 AND p.personal_id = u.psl_personal_id
	    	 AND a.ftn_aln_application_id = 'ZB'
	    	 AND trim(u.USER_ID) = trim(?)"""
  }
  /**
   * writes messages to table
   */

  def writeInMsgTable(con: Connection, msgType: String, msg: String, prio: String, sqlErr: String) = {

    var cStmt: CallableStatement = null
    try {
      cStmt = con.prepareCall(writeInMsgTbleQry)
      log.debug("WiteInMsgTable Mesg " + msg)
      cStmt.setString(1, msgType)
      cStmt.setString(2, msg)
      cStmt.setString(3, prio)
      cStmt.setString(4, sqlErr)

      cStmt.execute()
    } catch {
      case sqlE: SQLException => {
        log.error("writeInMsgTable() call failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("writeInMsgTable() call failed")
        throw e
      }
    } finally {
      if (cStmt != null) cStmt.close()
    }
  }

  def createSplitOrd(): ListBuffer[Long] = {
    var resultOrdLb = new ListBuffer[Long]
    val con = RootApp.datasource.getConnection()
    try {
      (filterEnty.ordType.equalsIgnoreCase(RootAppConstants.RUSH_TYP)) match {
        case true => resultOrdLb = getBBXDRUSHGlue.createSplitOrd(con)
        case _ => /*nothing to do */
      }
    } catch {
      case e: Exception => {
        log.error(" SCGLUE()=>createSplitOrd  is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (con != null) con.close()
    } //end of try
    resultOrdLb
  } // end of createSplitOrd
  
    //UFM-531 supplier Exchange for OMSO for new generated stock orders
    // to get new stock order Tid
   def getTid4StockOrder(ordNr:Long,con:Connection):ListBuffer[OMSOFlatEntity]={
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    var lbEntities = new ListBuffer[OMSOFlatEntity]()  
    try {
      pstmt = con.prepareStatement(tid4StockOrder)
      pstmt.setLong(1, ordNr) 
      rs = pstmt.executeQuery()
      while (rs.next()) {
        var phyQty = rs.getFloat("PhyQty")
        if (rs.wasNull()) phyQty = Float.NaN
        val omsoFlatEnty = OMSOFlatEntity(
          rs.getInt("ordNo"),
          rs.getString("ordType"),
          rs.getDate("ordDay"),
          rs.getDate("delDay"),
          rs.getInt("suppNo"),
          rs.getString("suppName"),
          rs.getInt("dcNo"),
          rs.getLong("projId"),
          rs.getInt("ord_tid"),
          rs.getInt("artNo"),
          rs.getInt("varNo"),
          rs.getInt("gebiNr"),
          rs.getInt("subSysNo"),
          phyQty,
          rs.getFloat("ordQty"),
          rs.getFloat("distQty"),
          rs.getFloat("price"),
          rs.getInt("projArtId"),
          rs.getString("articleStatus"),
          rs.getString("ordStatus"),
          rs.getFloat("ordQty"),
          rs.getFloat("price"))
        omsoFlatEnty.wws_head_status = (rs.getInt("wws_status_head"))
        omsoFlatEnty.wws_child_status = (rs.getInt("wws_status_child"))
        omsoFlatEnty.oldDelDay = (rs.getDate("oldDelDay"))
        omsoFlatEnty.newOrdNo = (rs.getInt("newOrdNo"))
        omsoFlatEnty.vorbest_id = (rs.getLong("oldOrdNr"))
        lbEntities.append(omsoFlatEnty)
      }
    } 
     catch {
      case e: Exception => {
        log.error("error while executing getEntities in OMSO supplier exchange", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    }
    lbEntities
   }
  
    //UFM-531 supplier Exchange for OMSO for new generated stock orders
 def getidMap(artTuple:(Long,Int),con:Connection): HashMap[(Int,Int),(Int,Int,Int,Int,Int,Int,Int,Long,Long,Int,String,String)] = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var con:Connection=null
    var tidTuple = new HashMap[(Int,Int),(Int,Int,Int,Int,Int,Int,Int,Long,Long,Int,String,String)]()  
    try {  
      con=RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(getTidsToDeleteDistribution)   
      pstmt.setLong(1,artTuple._1)
       pstmt.setInt(2, artTuple._2)
       rs = pstmt.executeQuery()
      while (rs.next()) {     
        var tid=rs.getInt("tid")
        var tid_lief=rs.getInt("tid_lief")
        var artNr = rs.getInt("ART_NR")
        var varNr = rs.getInt("VAR")
        var gebi_nr =rs.getInt("gebi_nr")
        var subsys_art_nr =rs.getInt("subsys_art_nr")
        var soll_menge_1 =rs.getInt("soll_menge_1")
        var akt_menge_1 =rs.getInt("akt_menge_1")    
        var markt_bestell_pos_1=rs.getLong("markt_bestell_pos_1")
        var markt_bestell_nr_1=rs.getLong("markt_bestell_nr_1")
        var projektartikel_xd_id=rs.getInt("projektartikel_xd_id")
        var bestellung_zugeordnet= rs.getInt("bestellung_zugeordnet")
        var status_export_store=rs.getString("status_export_store")
        var status_export_mdls= rs.getString("status_export_mdls")
            
        tidTuple += ( (tid,projektartikel_xd_id)->( tid_lief,artNr,varNr,gebi_nr,subsys_art_nr,soll_menge_1,akt_menge_1,markt_bestell_pos_1,markt_bestell_nr_1,bestellung_zugeordnet,status_export_store,status_export_mdls))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getidMap() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getidMap() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if(con!=null)con.close()
    }
     log.info(" gettidTuple completed"+tidTuple)
    tidTuple
  }// tidTuple

     //UFM-531 supplier Exchange for OMSO for new generated stock orders
   def getEntities(OrdNrs: String, puar: Int): ListBuffer[OIGenericEntity] = {
    var con: Connection = null
    var rs: ResultSet = null
    var pstmt: PreparedStatement = null
    var lbEntities = new ListBuffer[OIGenericEntity]()
    try {
      con = RootApp.datasource.getConnection()
      pstmt = con.prepareStatement(getorderListQuery(OrdNrs))
     
      rs = pstmt.executeQuery()
      while (rs.next()) {
        val oiGenEnty = OIGenericEntity(
          puar,
          rs.getLong("TID"),
          rs.getLong("ORDNO"),
          rs.getDate("ORDDAY"),
          rs.getDate("DELDAY"),
          rs.getInt("SUPPNO"),
          rs.getString("ORD_TYP"),
          rs.getString("ORD_STATUS"),
          0)
        oiGenEnty.projId = rs.getLong("PROJID")
        lbEntities.append(oiGenEnty)
      }
    } catch {
      case e: Exception => {
        log.error("error while executing getEntities in OMSO Supplier Exchange", e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    }
    lbEntities
  }
   
   
  def setBackStock(stockDiff: Float, tid: Long, projArtId: Int, con: Connection): Unit = {
    var pstmt: PreparedStatement = null
    try {
      /*set back the deleted qty in zb_lief_bestellung.verteilte_menge column*/
      log.debug(" SCGLUE() => doDelete()  updQry4SetBackStoc: " + updQry4SetBackStoc)

      log.debug(" setBackStock() => stockDiff: " + stockDiff)
      log.debug(" setBackStock() => tid: " + tid)
      log.debug(" setBackStock() => projArtId: " + projArtId)

      pstmt = con.prepareStatement(updQry4SetBackStoc)
      /* Updating the deleted stoc in  zb_lief_bestellung.verteilte_menge column  */
      pstmt.setFloat(1, stockDiff) // akt_menge_1
      /* To set the auditing fields */
      pstmt.setString(2, filterEnty.userID.substring(0,11))
      pstmt.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))
      /*where clauss*/
      pstmt.setLong(4, tid) // tid_lief
      pstmt.setInt(5, projArtId) // projektartikel_xd_id
      pstmt.execute()
      log.debug(" SCGLUE() => setBackStock()   successfully done .. for tid[ " + tid + "]")
    } catch {
      case sqlE: SQLException => {
        log.error("SCGLUE() =>  setBackStock() SQL operation is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("SCGLUE() =>  setBackStock() operation is failed:" ,e)
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmt != null) pstmt.close()
    } //end of try
  } // end of setBackStock

      //UFM-531 supplier Exchange for OMSO for new generated stock orders   
   /**To add stock order, insert new records in zb_bkz_verteilung with combination of store tid  and stock order tid_lief values*/
  def insertStockDistRecords( list: HashMap[(Int, Int), (Int, Int, Int, Int, Int, Int, Int, Long, Long,Int,String,String)], tid_lief:Long,con:Connection): Int = {
    var result = 0
    val pstmtChild: PreparedStatement = con.prepareStatement(query4DistChildTab)
    try {
      list.foreach { ele =>
        log.debug("insertStockDistRecords" + query4DistChildTab)
        pstmtChild.setLong(1, ele._1._1)
        pstmtChild.setLong(2, tid_lief)
        pstmtChild.setInt(3, ele._2._2)
        pstmtChild.setInt(4, ele._2._3)
        pstmtChild.setInt(5, ele._2._4)
        pstmtChild.setInt(6, ele._2._5)
        log.info(ele._2._6 + "------------------------------------soll_menge----------------------------")
        pstmtChild.setInt(7, ele._2._6)
        log.info(ele._2._7 + "---------------------------ake_menge-------------------------------------")
        pstmtChild.setInt(8, ele._2._7)
        pstmtChild.setLong(9, ele._2._8)
        pstmtChild.setLong(10, ele._2._9)
        pstmtChild.setString(11, ele._2._11) //status_export_store
        pstmtChild.setString(12, ele._2._12) //status_export_mdls
          
        /* To set the maintenance fields */
        pstmtChild.setString(13, filterEnty.userID.substring(0, 11)) //ERST_PERS_NR
        pstmtChild.setTimestamp(14, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
        pstmtChild.setString(15, filterEnty.userID.substring(0, 11)) //AEND_PERS_NR
        pstmtChild.setTimestamp(16, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT

        pstmtChild.setInt(17, ele._1._2) // PROJEKTARTIKEL_XD_ID
         pstmtChild.setInt(18, ele._2._10) // BESTELLUNG_ZUGEORDNET
        pstmtChild.addBatch()
      }
      var lrt = pstmtChild.executeBatch()

      /*set back the difference  qty in zb_lief_bestellung.verteilte_menge column*/
      var updQty = 0f

      /*get the  updated new qty  */
      list.foreach(stEle => {
        updQty += (stEle._2._7)
      }) // end of stEle loop          

      /*find the distribution fro the stores and update in stock table */
      val stockDiff = updQty

      /* set back the distribution zb_lief_bestellung */

      setBackStock(stockDiff, tid_lief, list.head._1._2, con)

    } catch {
      case sqlE: SQLException => {
        log.error("insertStockDistRecords operation is failed for SA")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("insertStockDistRecords operation is failed for SA")
        result = -1
        throw e
      }
    } finally {
      if (pstmtChild != null) pstmtChild.close()
    } //end of finally
    result
  }

    def doDelete(ordEnt:OMSOFlatEntity , con: Connection): Int = {
    var result = 0
    var pstmtOrdChild: PreparedStatement = null
    var pstmtAddDel: PreparedStatement = null
    var pstmtDist: PreparedStatement = null
    try {
      pstmtOrdChild = con.prepareStatement(delArtAtOrdQuery) //zb_lief_bestellung
      pstmtAddDel = con.prepareStatement(delAddedArtOrdQuery) //zb_lief_bestellung
      pstmtDist = con.prepareStatement(delArtAtDistQuery) //zb_bkz_verteilung
      val deleteArtList = ListBuffer(ordEnt)
      log.info(" the deleted article list"+deleteArtList)
      var isExcuteDist = false
      var isAddArtExists = false
      var isDelArtExists = false
      deleteArtList.isEmpty match {
        case true => log.debug("")
        case false => {
          log.debug(" delArtAtOrdQuery=> " + delArtAtOrdQuery)

          deleteArtList.foreach(artEle => {
            artEle.articleStatus match {
              case RootAppConstants.STATUS_ADD => {
               /**QC31580*/
               /* where Clause  */
                pstmtAddDel.setLong(1,artEle.ordNo )
                pstmtAddDel.setInt(2,artEle.projArtId )
                pstmtAddDel.addBatch()
                isAddArtExists = true

              }
              case _ => {
            /*QC19033*/
            pstmtOrdChild.setFloat(1,artEle.ordQty)
            /* To set the auditing fields */
              val userId=   filterEnty.userID.substring(0,11)
            pstmtOrdChild.setString(2, userId)
            pstmtOrdChild.setTimestamp(3, DateUtil.utilDateToSqlTimestamp(new Date()))

            /* where Clause  */
            pstmtOrdChild.setLong(4, artEle.ordNo)
            pstmtOrdChild.setInt(5, artEle.projArtId )
            pstmtOrdChild.addBatch()
            isDelArtExists = true

            /* if at least one distribution exists then update in zb_bkz_verteilung table */
            artEle.distQty > 0 match {
              case false => log.debug("")
              case true => {
                isExcuteDist = true
                log.debug(" delArtAtDistQuery=> " + delArtAtDistQuery)
                /* To set the auditing fields */
                
             val userId=   filterEnty.userID.substring(0,11)
                pstmtDist.setString(1, userId)
                pstmtDist.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))

                /* where Clause  */
                pstmtDist.setLong(3, artEle.ord_tid)
                pstmtDist.setInt(4, artEle.projArtId)
                pstmtDist.addBatch()
              } // end of inner case 

                }
              }

            } // end of inner match             
          }) // end of article loop

          /* To capture the deleted orders, which will be used in STAS msg while saving*/
          captureDeletedOrders(ordEnt)

          if(isDelArtExists) pstmtOrdChild.executeBatch()
          if (isExcuteDist) pstmtDist.executeBatch()
          if(isAddArtExists) pstmtAddDel.executeBatch()
          log.debug(" article Delete  successfully done .. for ordNr[ " + ordEnt.ordNo + "]")
        } // end of outer case false
      } // end of outer match            

    } catch {
      case sqlE: SQLException => {
        log.error("doDelete() SQL operation is failed: " ,sqlE)
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("doDelete() operation is failed: " ,e)
        result = -1
        throw e
      }
    } finally {
      /* do finally operations */
      if (pstmtOrdChild != null) pstmtOrdChild.close()
      if (pstmtDist != null) pstmtDist.close()

    } //end of try
    result
  } // end of  doDelete
    
    
  /**
   * This method will insert  record into zb_t_export_steuerung_xd table with exp_type values 10 and 11
   */
  def doIns2Steuerung(dcNo:Int,delday:Date,con:Connection): Int = {
    var result = 0
    var pstmt: PreparedStatement = null
    val expTypeMDLS = 10
    val expTypeStore = 11
 
    try {    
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
        pstmt.setString(5, filterEnty.userID.substring(0, 11)) //ERST_PERS_NR
        pstmt.setTimestamp(6, DateUtil.utilDateToSqlTimestamp(new Date())) //ERST_DAT
        pstmt.setString(7, filterEnty.userID.substring(0, 11)) //AEND_PERS_NR
        pstmt.setTimestamp(8, DateUtil.utilDateToSqlTimestamp(new Date())) //LETZ_AEND_DAT        
        pstmt.setInt(9, filterEnty.puar) // EKSG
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
    } //end of try
    result
  } // end of  doIns2Steuerung  

    
     def doExport(con: Connection): String = {
    log.info("Start: PRED Order Export clicked");
    try {
      val result = exportPredOrders(con)
      log.debug("PRED Order doExport() result:" + result)
      result
    } catch {
      case e: Exception => {
        log.debug("  SCGLUE() => doExport() for PRED Orders export failed " ,e)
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

      stmt = con.prepareCall("{? = call ZB150K01.export_105_rush_pred(?,trunc(?))}")
      log.debug(" exportPredOrders: procedure  { ? = call ZB150K01.export_105_rush_pred(?,?)} ")
      log.debug("Export a PRED order with Order day : " + DateUtil.toSqlDate())
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      //set Input parameters
      stmt.setString(2,RootAppConstants.PRED_TYP)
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
 

    
  def canOrdDel(tid: Long, con: Connection): Boolean = {
    var result = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" SCGLUE()=> qry4CheckOrdDel :=> " + qry4CheckOrdDel)
      pstmt = con.prepareStatement(qry4CheckOrdDel)
      pstmt.setLong(1, tid)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        result = if (rs.getInt("cnt") == 0) true else false
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error(" SCGLUE() => canOrdDel ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("SCGLUE() =>  canOrdDel ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result
  } // end of canOrdDel 
  
  def canOrdDel4(tid: OMSOFlatEntity, con: Connection): Boolean = {
    var result = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" OMSOCUDGlue()=> qry4CheckOrdDel :=> " + qry4CheckOrdDel)
        pstmt = con.prepareStatement(delOrdAtOrdQuery) // update zb_bestellung
        log.debug(" delOrdAtOrdQuery=>" + delOrdAtOrdQuery)
        /* To set the auditing fields */
        pstmt.setString(1,filterEnty.userID.substring(0, 11))
        pstmt.setTimestamp(2, DateUtil.utilDateToSqlTimestamp(new Date()))
        /* where Clause  */
        pstmt.setLong(3, tid.ordNo)
        pstmt.execute()
        log.debug(" order  successfully deleted .. for ordNr[ " + tid.ordNo + "]")
    }
  catch {
      case sqlE: SQLException => {
        log.error(" OMSOCUDGlue() => canOrdDel ()  Getting  tid  failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("OMSOCUDGlue() =>  canOrdDel ()  Getting  tid failed :" ,e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    }
    result  
  }

    
   /* check MDLS/STORE record existence in  zb_t_export_steuerung_xd table for the export triggering */
  def isRecExistInSteuerung(dcNo:Int,delday:Date,expType: Int, con: Connection): Boolean = {
    var blnExists = false
    var pstmt: PreparedStatement = null
    try {
      log.debug(" qry2CheckRecInSteuerung=> " + qry2CheckRecInSteuerung)
      pstmt = con.prepareStatement(qry2CheckRecInSteuerung)
      pstmt.setInt(1, expType)
      pstmt.setInt(2, RootApp.vl_HierLfd)
      pstmt.setInt(3,filterEnty.puar)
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
        log.error(" SCGLUE() => isMDLSRecExistInSteuerung ()      failed  :" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("SCGLUE() =>  isMDLSRecExistInSteuerung ()     failed :" ,e)
        throw e
      }
    } finally {

      if (pstmt != null) pstmt.close()
    } //end of try
    blnExists
  } //end of isMDLSRecExistInSteuerung  

 // maintains all the deleted orders to avoid discrepencies in STAS distribution
  def captureDeletedOrders(ordEnt:OMSOFlatEntity): Unit = {
    ListBuffer(ordEnt).foreach(artEle => {
      RootApp.fillDeleteOrdList(new OMSOFlatEntity(
        artEle.ordNo,
        artEle.ordType,
        artEle.ordDay,
        artEle.delDay,
        artEle.suppNo,
        artEle.suppName,
        artEle.dcNo,
        artEle.projectId,
        artEle.ord_tid,
        artEle.art,
        artEle.varient,
        artEle.gebi,
        artEle.subSys,
        0,
        0,
        0,
        0,
        artEle.projArtId,
        artEle.articleStatus,
        artEle.ordStatus,
        0,
        0))
    })

    RootApp.getDeleteOrdList.foreach(Ele => log.debug("deleted article ........" + Ele.art.toString + " " + Ele.ordNo + " " + Ele.ord_tid))
  } //end of captureDeletedOrders

  /*
   *UFM-578 enhancement of Web Service to TO for resend functionality*/
  def updStatus4ResendWWS(con: Connection, ordNumList: List[java.math.BigDecimal]) {
    var pstmt: PreparedStatement = null
    var result = 0
    try {
      ordNumList.foreach(ordNum => {
        pstmt = con.prepareStatement(updateStatus4ResendQry)
        pstmt.setBigDecimal(1, ordNum)
        result = pstmt.executeUpdate()
        if (result == 1) log.info("update updStatus4ResendWWS is done:" + ordNum)
        else log.info("update updStatus4ResendWWS is not done:" + ordNum)
      })
    } catch {
      case e: Exception => log.error("Status update updStatus4ResendWWS Failed", e)
    } finally {
      if (pstmt != null) pstmt.close()
    }
  }
  
  val EmailPdfFaxQry=""" select screen_email,screen_fax,screen_pdf,autoexp_email,autoexp_fax,autoexp_pdf from zb_eksg_xd where eksg=?"""

  def getBesttArtQry(orderList:List[Long]) = """SELECT DISTINCT zb.bestell_nr as ordNum, zb.bestell_art  as ordArt
         								FROM zb_bestellung zb		
  										WHERE  zb.bestell_nr in("""+orderList.mkString(",")+""") 
    					"""

  val updOrdFAXStatusQry = """update zb_bestellung  set fax_status = ?, aend_pers_nr = ? ,letz_aend_dat = sysdate where bestell_nr= ?"""

  val paxdSupQry = """ SELECT LIEF_NR as paxdSup FROM ZB_t_paxd_lieferanten_xd"""
  val vtoSupQry = """ SELECT LIEF_NR as vtoSup,supp_type suppType, WS_KZ as wsFlag  FROM ZB_supplier """ 
  val writeInMsgTbleQry = """{call ZB010K01.log_msg(?,?,?,?)}"""

  val getOrdNumsQry = """ 
		     select distinct dist.tid as ordNum 
		  			FROM zb_bestellung dist,
						 zb_bkz_verteilung zbkz,
						 zb_projekte_vl_xd prosl,
						 ZB_VL sl
					WHERE dist.tid=zbkz.tid_lief
					  and dist.projekt_xd_id=prosl.projekt_xd_id
					  and prosl.vl_id=sl.vl_id
					  and dist.liefer_dat=trunc(?) 
					  and dist.erste_zweite_lief_kz=? 
					  and dist.lief_nr=? 
					  and dist.PROJEKT_XD_ID=?
					  and sl.hier_lfd=? 
					  and dist.bestell_dat=trunc(?) 
					  and dist.bestell_typ= ? 
    """
  
  val qryGetEmailForPuarID ="""  select email_name from zb_eksg_xd where eksg=? """
   val UpdateProArtQuery = """
    update zb_bkz_verteilung set akt_menge_1=0, aend_pers_nr =?,
          letz_aend_dat =sysdate   where PROJEKTARTIKEL_XD_ID=? and  tid=? and tid_lief=?
    """
      
/* To get the Intra day  Entities*/
  
val intraDeldayQuery4SA = """
    SELECT distinct s.bestell_typ as ord_typ,s.projekt_xd_id, sa.PROJEKTARTIKEL_XD_ID, pro.IBC_KZ,s.lief_nr as suppNo,s.eksg_xd_id,
       s.bestell_dat,s.liefer_dat, o.bestell_typ as dist_typ, sa.tid, sa.tid_lief,sa.art_nr, sa.var, sa.gebi_nr,
       NVL (soll_menge_1 + soll_menge_2 + soll_menge_3 + soll_menge_4, 0) soll_menge,
       NVL (akt_menge_1 + akt_menge_2 + akt_menge_3 + akt_menge_4, 0) akt_menge,
       sa.status_export_store,sa.status_export_mdls, sa.markt_bestell_nr_1,sa.markt_bestell_pos_1,s.lager_lief_nr
      FROM zb_bestellung s, zb_bkz_verteilung sa,zb_bestellung o, zb_projektartikel_xd pro,zb_eksg_xd eksg
     WHERE s.tid = sa.tid and o.tid = sa.tid_lief
    and pro.PROJEKTARTIKEL_XD_ID=sa.PROJEKTARTIKEL_XD_ID
    and eksg.eksg_xd_id=s.eksg_xd_id
    and sa.status_export_mdls  NOT in ('EXP','EPR')
   and sa.status_export_store  NOT in ('EXP','EPR')
   and eksg.eksg=? -- eksg
   and s.bestell_dat =trunc(?)-- order date
   and s.liefer_dat=trunc(?) -- deldate
   and s.projekt_xd_id=? -- projId
   and akt_menge_1>0
   """

 def getorderListQuery(ordNrs:String)={
  " select tid AS TID,BESTELL_NR AS ORDNO,bestell_typ  AS ORD_TYP,bestell_dat  AS ORDDAY,liefer_dat  AS DELDAY,Lief_nr  AS SUPPNO,BESTELL_STATUS as ORD_STATUS,PROJEKT_XD_ID  AS PROJID from zb_bestellung where bestell_nr in(" + ordNrs + ")"
  }

  val tid4StockOrder= """
   select 
							 zb.bestell_nr    			as ordNo
							,zb.bestell_dat   			as ordDay
							,zb.bestell_typ   			as ordType
							,zb.liefer_dat    			as delDay
							,zb.lief_nr       			as suppNo
		  					,zb.bestell_status 			as ordStatus
							,ll.match_name    			as suppName 
							,zb.lager_lief_nr 			as dcNo
							,zb.projekt_xd_id 			as projId
							,zb.tid          			as ord_tid
							,zlb.art_nr       			as artNo
							,zlb.var          			as varNo
							,zlb.gebi_nr      			as gebiNr
						    ,zlb.subsys_art_nr 			as subSysNo
							,zlb.liefer_menge    		as phyQty
                            ,zlb.bestell_menge   		as ordQty
							,zlb.verteilte_menge 		as distQty
							,zlb.ek_preis_eur  			as price
							,zlb.projektartikel_xd_id   as projArtId
		  					,zlb.artikel_status  		as articleStatus
		  					,zb.liefer_dat_letzt		as oldDelDay
                ,zb.vorbest_xd_id       as oldOrdNr
                ,nvl(zb.bestellung_xd_id,0) as wws_status_head
                ,nvl(zlb.bestellung_xd_id,0) as wws_status_child
                ,zlb.MARKT_BESTELL_ART_XD_ID  as newOrdNo
                
						from 
							 zb_bestellung  zb
							,zb_lief_bestellung zlb 
							,li_lieferant ll
						where 1               = 1 
						and   zb.tid          = zlb.tid
						and   zb.lief_nr      = ll.lief_nr
						and   zb.bestell_status != 'NEW'
						and   zlb.artikel_status  is not null 
                        and   zlb.MARKT_BESTELL_ART_XD_ID =? 
    """
  
  
  var getTidsToDeleteDistribution="""
    
    select tid,tid_lief,art_nr ,var ,gebi_nr ,subsys_art_nr,soll_menge_1,akt_menge_1,markt_bestell_pos_1,markt_bestell_nr_1 , projektartikel_xd_id ,bestellung_zugeordnet ,status_export_store,status_export_mdls from zb_bkz_verteilung  where 
    tid_lief=? and projektartikel_xd_id=?  and AKT_MENGE_1>0 
    """
  
   
  /**
   * Query to insert a new PRED record into ZB_BKZ_VERTEILUNG.
   */
  val query4DistChildTab = """
			     
   			      insert into ZB_BKZ_VERTEILUNG 
												( 
												TID                            
												,TID_LIEF                       
												,ART_NR                         
												,VAR                            
												,GEBI_NR                        
												,SUBSYS_ART_NR                  
												,SOLL_MENGE_1                   
												,SOLL_MENGE_2                   
												,SOLL_MENGE_3                   
												,SOLL_MENGE_4                   
												,AKT_MENGE_1                    
												,AKT_MENGE_2                    
												,AKT_MENGE_3                    
												,AKT_MENGE_4                    
												,LETZTE_GES_MENGE               
												,MARKT_BESTELL_POS_1            
												,MARKT_BESTELL_POS_2            
												,MARKT_BESTELL_POS_3            
												,MARKT_BESTELL_POS_4            
												,MARKT_BESTELL_NR_1             
												,MARKT_BESTELL_NR_2             
												,MARKT_BESTELL_NR_3             
												,MARKT_BESTELL_NR_4             
												,MIAB_MENGE                     
												,VIELFACH_KZ                    
												,GESPERRT                       
												,VERTEIL_KZ                     
												,STATUS                         
												,EXPORT_NUMMER                  
												,STATUS_EXPORT_STORE            
												,STATUS_EXPORT_MDLS             
												,ERST_PERS_NR                   
												,ERST_DAT                       
												,AEND_PERS_NR                   
												,LETZ_AEND_DAT                  
												,PROJEKTARTIKEL_XD_ID           
												,BESTELLUNG_ZUGEORDNET          
												,WA_MENGE                       
												,WA_BOX                         
												) 
										values (
										        ?            ----TID                            
										       ,?             ----TID_LIEF                       
										       ,?             ----ART_NR                         
										       ,?             ----VAR                            
										       ,?             ----GEBI_NR                        
										       ,?             ----SUBSYS_ART_NR                  
										       ,?            ----SOLL_MENGE_1                   
										       ,0             ----SOLL_MENGE_2                   
										       ,0             ----SOLL_MENGE_3                   
										       ,0             ----SOLL_MENGE_4                   
										       ,?              ----AKT_MENGE_1                    
										       ,0             ----AKT_MENGE_2                    
										       ,0             ----AKT_MENGE_3                    
										       ,0             ----AKT_MENGE_4                    
										       ,null          ----LETZTE_GES_MENGE               
										       ,?             ----MARKT_BESTELL_POS_1            
										       ,0             ----MARKT_BESTELL_POS_2            
										       ,0             ----MARKT_BESTELL_POS_3            
										       ,0             ----MARKT_BESTELL_POS_4            
										       ,?             ----MARKT_BESTELL_NR_1             
										       ,0             ----MARKT_BESTELL_NR_2             
										       ,0             ----MARKT_BESTELL_NR_3             
										       ,0             ----MARKT_BESTELL_NR_4             
										       ,1             ----MIAB_MENGE                     
										       ,0             ----VIELFACH_KZ                    
										       ,0             ----GESPERRT                       
										       ,0             ----VERTEIL_KZ                     
										       ,2             ----EXPORT_NUMMER 
                           ,null          ----STATUS
										       ,?             ----STATUS_EXPORT_STORE            
										       ,?             ----STATUS_EXPORT_MDLS             
										       ,?             ----ERST_PERS_NR                   
										       ,?             ----ERST_DAT                       
										       ,?             ----AEND_PERS_NR                   
										       ,?             ----LETZ_AEND_DAT                  
										       ,?             ----PROJEKTARTIKEL_XD_ID  
										       ,?             ----BESTELLUNG_ZUGEORDNET         
										       ,null          ----WA_MENGE                       
										       ,null          ----WA_BOX                         
										    )
        """
  
  
  
   
           /*Query to update  store assigned qty difference  in zb_lief_bestellung.verteilte_menge   */
  val updQry4SetBackStoc = """ 
						update zb_lief_bestellung zlb 
						       set zlb.verteilte_menge = greatest(nvl( verteilte_menge,0) + ( ? ) ,0) 
                                  ,zlb.aend_pers_nr  = ?
                                  ,zlb.letz_aend_dat = ?
  
						where 1                         = 1 
						and  zlb.tid                    = ?
						and  zlb.projektartikel_xd_id   = ?
  
"""

  
  
  /*
   *  query for the status update for deleted order in  zb_bestellung table based on the given  order Nr 
   */
  var delOrdAtOrdQuery = """ 
	   				update zb_bestellung set bestell_status = '""" + RootAppConstants.STATUS_PRE_DEL + """'
     										, aend_pers_nr  = ?
     										, letz_aend_dat = ?  
     										,bestellung_xd_id=0
	     			where  1       = 1
	     			and bestell_nr = ?   
	   			"""

  /*
   *  query for the status update for deleted articles in  ZB_LIEF_BESTELLUNG table based on the given  project article id  and order Nr 
   */
  var delArtAtOrdQuery = """ 
	   				update zb_lief_bestellung set artikel_status   = '""" + RootAppConstants.STATUS_PRE_DEL + """'
     											, bestell_menge    = 0
       											, liefer_menge     = null
     											, verteilte_menge  = 0
	   											, we_menge         = 0
	   											, we_box           = 0
	   											, bestell_menge_letzt = ?	   				
     											, aend_pers_nr     = ?
     										    , letz_aend_dat    = ?  
     										    ,bestellung_xd_id=0
 					where  1                  = 1 
 					and  bestell_nr           = ? 
 					and  projektartikel_xd_id = ?  
	   			"""

            
  /*
   *  query for the physical delete of the article which is just added and not yet exported. 
   */
  var delAddedArtOrdQuery = """ 
            delete zb_lief_bestellung  
          where  1                  = 1 
          and  bestell_nr           = ? 
          and  projektartikel_xd_id = ?
          and artikel_status   = '""" + RootAppConstants.STATUS_ADD + """'
	   			"""
          
          
          
  /* query for order if all the article under that order are  deleted. */
  val qry4CheckOrdDel = """
					select count(*)  as cnt
  					from zb_lief_bestellung 
					where 1=1 
					and ( artikel_status not in (   '""" + RootAppConstants.STATUS_PRE_DEL + """'   ,'""" + RootAppConstants.STATUS_DEL + """'  )    or  artikel_status  is   null ) 
					and tid = ?  
  """
  
					/**
   *        update the delivery day of the order
   */
  var qtyOrdDelDayUpd = """ 
	   				update zb_bestellung set bestell_status = '""" + RootAppConstants.STATUS_DAT_UPD + """'   
		   										, liefer_dat      = ? 
		   										, liefer_dat_letzt = ?
	   											, aend_pers_nr       = ?
		   										, letz_aend_dat      = ? 
												,bestellung_xd_id=0 
		   			where  1				  = 1 
		   			and  bestell_nr 		  = ? 
	   			"""
	   				 /*
   *  query for the status update for deleted articles in  zb_bkz_verteilung table based on the given  project article id   and order Nr 
   */
  var delArtAtDistQuery = """ 
						update  zb_bkz_verteilung zbv set zbv.status 			  = decode(zbv.status_export_mdls, '""" + RootAppConstants.STATUS_EXP + """', '""" + RootAppConstants.STATUS_QU_UPD + """' 
																												  ,zbv.status
																												)
     													 ,akt_menge_1             = 0
     													 ,akt_menge_2             = 0
     													 ,akt_menge_3             = 0
     													 ,akt_menge_4             = 0
     													 ,wa_menge                = 0
     													 ,wa_box                  = 0
     													 ,aend_pers_nr            = ?
     										    		 ,letz_aend_dat           = ?  
     										    		 ,bestellung_xd_id=0     
     										    		 
						where 1=1 
						and  ( akt_menge_1 +akt_menge_2 + akt_menge_3 +akt_menge_4) > 0
						and  zbv.tid_lief 				= ?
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
 val updateStatus4ResendQry =""" update zb_bestellung set bestellung_xd_id=3  where bestell_nr =? """
 
  val updateStockOrderNotifyQuery = """ 
          UPDATE 
              zb_bestellung SET bestell_status = ?,              
              LETZ_AEND_DAT     = sysdate,
              aend_pers_nr    = ?
              WHERE bestell_NR =?
        """
  
   val updateArticleStats4StockOrderNotifyQuery = """ 
         UPDATE
            ZB_LIEF_BESTELLUNG SET artikel_status = NULL,
             BESTELL_MENGE_LETZT = NULL,
             EK_PREIS_EUR_LETZT = NULL,
             LETZ_AEND_DAT = sysdate,
              aend_pers_nr = ?
              WHERE bestell_NR =?
              and artikel_status in ('NOTIFY','NOTIFY_ADD','NOTIFY_DEL')
        """
   
    val updateoldDelDay4StockOrderNotifyQuery = """ 
        UPDATE 
              zb_bestellung SET LIEFER_DAT_LETZT = NULL,              
              LETZ_AEND_DAT     = sysdate,
              aend_pers_nr    = ?
              WHERE bestell_NR =?
              And Bestell_status= 'NOTIFIED'
        """
 }

