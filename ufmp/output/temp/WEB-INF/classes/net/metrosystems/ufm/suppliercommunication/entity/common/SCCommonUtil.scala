package net.metrosystems.ufm.suppliercommunication.entity.common

import java.sql.{PreparedStatement,SQLException,Connection,ResultSet}
import java.math.{BigDecimal,BigInteger}
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.generalparameter.entity.SteeringParamEntity
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import java.util.Date
import scala.math.{ abs, pow, round }
import net.metrosystems.ufm.suppliercommunication.entity.SCFilterEntity
import java.sql.CallableStatement

object SCCommonUtil {

  var country: String = null
  var localeCurrencyCode: String = null

  /**
   * Gives the steering parameters entity
   */
  
  def getSteeringAndOrdRptsParams(): SteeringParamEntity = {
    val con = RootApp.datasource.getConnection
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val steeringParams = SteeringParamEntity(false, false, false, false, false, false, false, false, false, false, false,false,false,3)
    try {
      pStmt = con.prepareStatement("select NAME,N_VALUE,C_VALUE,L_VALUE from c02_parameters where NAME IN ('CONSIDER_SATURDAY_FOR_OPL_SHIFTING','NO_DELIVERY_ON_HOLIDAY','NO_DELIVERY_ON99','DISPODAY_HOLIDAY99','DISPODAY_SATURDAY','DISPODAY_SUNDAY','DELIVERYDAY_SATURDAY','DELIVERYDAY_SUNDAY','SUBSYS_ARTICLE_NUMBER','CORRECTION_LEADTIME_BBXD','CONSIDER_SUNDAY_LEADTIME_CORR','PRICE_ON_ORDERS','SUPP_ASSIGNM_ARTICLE_LEVEL','SUPP_ASSIGNM_DC_LEVEL','SUPP_ASSIGNM_STORE_LEVEL','SUPP_ASSIGNM_QUANTITY_VALUE','PRINT_FOREIGN_CURRENCY','PRINT_HEADER_IN_LOCAL_AND_ENG','ORDER_COMMENT_FIELD','ORDER_COMMENT_FIELD_ENG','EDI_FOR_DSD_ALLOW','EDI_EXPORT_ALLOW','EMAIL_LOV_FIELD','FARMER_CONCEPT_ENABLED','PRINT_TOTAL_AMOUNT','SHOW_MDLS_ART_NR_ON_REPORTS','COMS_ORDER_NUMBER') and structure = 'ZB' and user_id = 'ALL'")
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val paramName = rs.getString(1)
        var boolVal: Boolean = false
        var intVal: Integer = null
        var strVal: String = null
        var strLVal: String = null
        if (rs.getObject(2) != null) {
          intVal = rs.getInt(2)
          boolVal = intVal.toInt match { case 1 => true; case _ => false }
        }

        if (rs.getString(3) != null) {
          strVal = rs.getString(3)
          boolVal = strVal match { case "J" => true; case _ => false }
        }
        if (rs.getString(4) != null) {
          strLVal = rs.getString(4)
          boolVal = strVal match { case "J" => true; case _ => false }
        }

        paramName match {
          case "DISPODAY_SATURDAY" => steeringParams.satIsOrderDay_=(boolVal)
          case "DISPODAY_SUNDAY" => steeringParams.sunIsOrderDay_=(boolVal)
          case "DELIVERYDAY_SATURDAY" => steeringParams.satIsDeliveryDay_=(boolVal)
          case "DELIVERYDAY_SUNDAY" => steeringParams.sunIsDeliveryDay_=(boolVal)
          case "SUBSYS_ARTICLE_NUMBER" => steeringParams.subsysArtNo_=(boolVal)
          case "CORRECTION_LEADTIME_BBXD" => steeringParams.corrLeadtimeBBXD_=(intVal)
          case "CONSIDER_SUNDAY_LEADTIME_CORR" => steeringParams.considerSunLeadtimeCorr_=(boolVal)
          case "SUPP_ASSIGNM_ARTICLE_LEVEL" => steeringParams.articleLevel_=(boolVal)
          case "SUPP_ASSIGNM_DC_LEVEL" => steeringParams.dcLevel_=(boolVal)
          case "SUPP_ASSIGNM_STORE_LEVEL" => steeringParams.suplrAssignStoreLevel_=(boolVal)
          case "SUPP_ASSIGNM_QUANTITY_VALUE" => steeringParams.suplrAssignQtyVals_=(boolVal)
          case "PRICE_ON_ORDERS" => steeringParams.priceOnOrds_=(boolVal)
          case "PRINT_FOREIGN_CURRENCY" => steeringParams.printForeignCurr_=(boolVal)
          case "PRINT_HEADER_IN_LOCAL_AND_ENG" => steeringParams.printHeaderInLocalAndEng_=(boolVal)
          case "ORDER_COMMENT_FIELD" => steeringParams.ordComment_=(strLVal)
		      case "ORDER_COMMENT_FIELD_ENG" => steeringParams.ordCommentforforeign_=(strLVal)
          case "EDI_FOR_DSD_ALLOW" => steeringParams.ediForDSD_=(boolVal)
          case "EDI_EXPORT_ALLOW" => steeringParams.ediExportAllowed_=(boolVal)
          case "EMAIL_LOV_FIELD" => steeringParams.emailLOV_=(strVal)
          case "FARMER_CONCEPT_ENABLED" => steeringParams.farmerConceptEnbld_=(boolVal)
          case "PRINT_TOTAL_AMOUNT" => steeringParams.totAmtOnOrds_=(boolVal)
          case "SHOW_MDLS_ART_NR_ON_REPORTS" => steeringParams.showMDLSArtNr_=(boolVal)
          case "NO_DELIVERY_ON99" => steeringParams.noDeliveryOnHoliday99_=(boolVal)
          case "NO_DELIVERY_ON_HOLIDAY" => steeringParams.noDeliveryOnHoliday_=(boolVal)
          case "DISPODAY_HOLIDAY99" => steeringParams.DispoDayHoliday99_=(boolVal)
          case "CONSIDER_SATURDAY_FOR_OPL_SHIFTING" => steeringParams.satIsHolidayShift_=(boolVal)
          case "COMS_ORDER_NUMBER" => steeringParams.comsorder=(intVal)
        }
      }
    } catch {
      case e: Exception => {
       
        log.error("getSteeringAndOrdRptsParams has failed",e)
      }
    } finally {
      if (rs != null) rs.close()
      if(con != null) con.close()
    }
    steeringParams
  }

  /**Find Currency Information with SupNumber*/
  
  def findCurrencyInformation(supNumber: Long, con: Connection): CurrencyEntity = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var supplierCurrency: String = null
    var localeFactor: BigDecimal = null
    var entity: CurrencyEntity = null
    try {
      pStmt = con.prepareStatement(supCurrency)
      pStmt.setLong(1, supNumber)
      rs = pStmt.executeQuery()
      if (rs.next()) supplierCurrency = rs.getString(1)

      val localeCurrency = findLocaleCurrencyCode(con)

      val foreignCurrency = if (supplierCurrency != null && "".compareTo(supplierCurrency) != 0) supplierCurrency else localeCurrency
      if (localeCurrency != null && foreignCurrency != null && (localeCurrency.compareTo(foreignCurrency) != 0)) {
        localeFactor = findSupplierCurrencyFactor(con, localeCurrency, foreignCurrency)
      }
      entity = CurrencyEntity(localeCurrency, foreignCurrency, localeFactor)
    } catch {
      case e: Exception => {
        log.error("Error in findCurrencyInformation method due to of SCCommonUtil",e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    entity
  }
  
  /**	Find Country */
  
  def findCountry(con: Connection): String = {
    if (country == null) {
      var pStmt: PreparedStatement = null
      var rs: ResultSet = null
      try {
        pStmt = con.prepareStatement("select c02k01.C02P01_GET_PAR_C('BD','BD_COUNTRY' ) from dual ")
        rs = pStmt.executeQuery()
        if (rs.next()) country = rs.getString(1)
      } catch {
        case e: Exception => {
          log.error("Error in findCountry method of SCCommonUtil",e)
        }
      } finally {
        if (rs != null) rs.close()
        if (pStmt != null) pStmt.close()
      }
    }
    country
  }

  /**Find LocalCurrencyCode*/
  
  def findLocaleCurrencyCode(con: Connection): String = {
    if (localeCurrencyCode == null) {
      var pStmt: PreparedStatement = null
      var rs: ResultSet = null
      try {
        pStmt = con.prepareStatement("select c02k01.C02P01_GET_PAR_C('BD','CURRENCY_CODE_EURO' ) from dual ")
        rs = pStmt.executeQuery()
        if (rs.next()) localeCurrencyCode = rs.getString(1)
      } catch {
        case e: Exception => {
          log.error("Error in findLocaleCurrencyCode method of SCCommonUtil",e)
        }
      } finally {
        if (rs != null) rs.close()
        if (pStmt != null) pStmt.close()
      }
    }
    localeCurrencyCode
  }

  /**Find SupplierCurrencyFacotr using with locale Currrency*/
  
  def findSupplierCurrencyFactor(con: Connection, localeCur: String, foreignCur: String): BigDecimal = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var rs4Factor: ResultSet = null
    var localeInForeignCurrencyFactor: BigDecimal = null
    var localeFactor: BigDecimal = null
    var foreignFactor: BigDecimal = null
    try {
      pStmt = con.prepareStatement(currencyInfo)
      pStmt.setString(1, foreignCur)
      pStmt.setString(2, localeCur)
      rs = pStmt.executeQuery()

      if (rs.next()) {
        localeFactor = rs.getBigDecimal(1)
        foreignFactor = rs.getBigDecimal(2)
        if (localeFactor != null && foreignFactor != null) 
          localeInForeignCurrencyFactor = BigDecimal.valueOf(localeFactor.doubleValue() / foreignFactor.doubleValue())
      } else {
        pStmt.setString(1, localeCur)
        pStmt.setString(2, foreignCur)
        rs4Factor = pStmt.executeQuery()
        if (rs4Factor.next()) {
          localeFactor = rs4Factor.getBigDecimal(1)
          foreignFactor = rs4Factor.getBigDecimal(2)
          localeInForeignCurrencyFactor = foreignFactor
        }
      }
    } catch {
      case e: Exception => {
        log.error("Error in findSupplierCurrencyInfo method of SCCommonUtil",e)
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if (rs4Factor != null) rs4Factor.close()
    }
    localeInForeignCurrencyFactor
  }

/**  Find Company Information it means Address*/
  
  def findCompanyInfo(con: Connection): CompanyEntity = {
    var entity: CompanyEntity = new CompanyEntity()
    val param = new BigDecimal(RootApp.companyAdrSl)
    if (param != null && param != 0) {
      var pStmt: PreparedStatement = null
      var rs: ResultSet = null
      try {
        pStmt = con.prepareStatement("select a.adr_sl,  a.anrede, a.firma, a.name, a.strasse || ' ' || a.haus_nr, a.ort, a.plz_str from BD_ADRESSEN a where a.adr_sl = ? and sysdate between a.gueltig_ab and a.gueltig_bis")
        pStmt.setBigDecimal(1, param)
        rs = pStmt.executeQuery()
        if (rs.next()) {
          entity = CompanyEntity(rs.getString(4), rs.getString(5), rs.getString(7), rs.getString(6), new BigInteger(rs.getString(1)), rs.getString(2))
        }
      } catch {
        case e: Exception => log.error("Error in findLocaleCurrencyCode method of SCCommonUtil",e)
      } finally {
        if (rs != null) rs.close()
        if (pStmt != null) pStmt.close()
      }
    } else {
      log.info("Company Adr SL parameter is zero")
    }
    entity
  }

  /**Find Store AddressData with StoreHierNO*/
  
  def findStoreAddressData(storeHierNo: Integer, con: Connection): StoreEntity = {
    var entity: StoreEntity = null
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      pStmt = con.prepareStatement(storeAddress)
      pStmt.setInt(1, storeHierNo)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        entity = StoreEntity(rs.getString(1), rs.getString(2), rs.getString(3), rs.getString(4))
      }
    } catch {
      case e: Exception => log.error("Error in findStoreAddressData method of SCCommonUtil",e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    entity
  }
  
   /** Call Lead Correction Delete Data According to sundday holidays*/
  
   def calLeadtimeCorrDelDate(considerSunDay4LeadTmeCorr: Boolean, BBXDCorrLeadTime: Option[Int], delday: Date): Date = {
    var correctedDeliveryDate = DateUtil.getShiftedDay(delday, BBXDCorrLeadTime.get)
    if (!considerSunDay4LeadTmeCorr) {
//      for (i <- 1 to BBXDCorrLeadTime.get) {
//        if (DateUtil.isSunday(DateUtil.getShiftedDay(delday, -i)))
//          correctedDeliveryDate = DateUtil.getShiftedDay(correctedDeliveryDate, -1)
//      }
      //IM21327717 - ES_MCC - DC Delivery day set wrongly on Sunday
      if (DateUtil.isSunday(correctedDeliveryDate))
         correctedDeliveryDate = DateUtil.getShiftedDay(correctedDeliveryDate, -1)
    }
    correctedDeliveryDate
  }
   
 /*     def calLeadtimeCorrDelDateForDC(filterEnty:SCFilterEntity, BBXDCorrLeadTime: Option[Int], delday: Date): Date = {
    var correctedDeliveryDate = DateUtil.getShiftedDay(delday, BBXDCorrLeadTime.get)
   
     
    correctedDeliveryDate
  }
*/

     def calLeadtimeCorrDelDateForDC(dcNum:Int, ordDay: Date, delDay: Date): Date = {
     var stmt: CallableStatement = null
     val con = RootApp.datasource.getConnection()
    // var rs: ResultSet = null
    // var validDelDayDc:java.util.Date=null
    
    /** Get the In Memory Article Information */
    try {
      log.debug("Start exportPredOrders ...")

      stmt = con.prepareCall("{? = call zb020k01.GET_DC_DEL_DATE(?,trunc(?),trunc(?))}")
      log.debug(" calLeadtimeCorrDelDateForDC: function  call zb020k01.GET_DC_DEL_DATE(?,?,?) ")
       //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.DATE)
      //set Input parameters
      stmt.setInt(2, dcNum)
      stmt.setDate(3, DateUtil.toSqlDate(ordDay))
      stmt.setDate(4, DateUtil.toSqlDate(delDay))
      // Execute the procedure call 
       stmt.execute()
      val msg = stmt.getDate(1)
      println(msg)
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
      if(con!=null)con.close()
    } //end of finally
  } //end of calLeadtimeCorrDelDateForDC
   

   /**Find Sales line id for StoreHierNO*/
  
  def findSL4StoreId(storeHierNo: Integer, con: Connection): Int = {
    var slId = 0
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      pStmt = con.prepareStatement(qryToGetSLId4store)
      pStmt.setInt(1, storeHierNo)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        slId = rs.getInt("sl")
      }
    } catch {
      case e: Exception => log.error("Error in findSL4StoreId method of SCCommonUtil",e)
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    slId
  }

  val storeAddress = """
				    SELECT a.strasse, a.haus_nr, a.plz_str, a.ort FROM bd_adressen a
				    	 WHERE a.adr_sl = (SELECT b.adr_sl FROM rt_bkz2 b WHERE b.hier_lfd = ? 
				    	 AND TRUNC(sysdate) BETWEEN b.gueltig_ab AND b.gueltig_bis ) 
				    	 AND TRUNC(sysdate) BETWEEN a.gueltig_ab AND a.gueltig_bis
		  			"""

  val supCurrency = """
		  			SELECT b.rg_waehrung FROM li_zahlung b
		  			WHERE TRUNC(sysdate) BETWEEN b.gueltig_ab AND b.gueltig_bis
		  			AND b.lief_nr = ?
		  		  """

  val currencyInfo = """
      		SELECT a.bezugsbasis_quelle, a.wechselkurs FROM rt_wechselkurse a
	    	 	WHERE TRUNC(sysdate) BETWEEN a.gueltig_ab AND a.gueltig_bis
	    	 	AND a.iso_code_quelle = ?
	    	 	AND a.iso_code_ziel = ?
      				"""

  
  val qryToGetSLId4store  = """SELECT   vl2.vl sl
                         
                          FROM   zb_rt_bkz2_view bkz2, rt_vl2 vl2
                         WHERE       bkz2.hier_lfd = ?
                                 AND sysdate BETWEEN bkz2.gueltig_ab AND bkz2.gueltig_bis
                                 AND bkz2.vl = vl2.vl
                                 AND sysdate BETWEEN vl2.gueltig_ab AND vl2.gueltig_bis """

}
@serializable
class SCCommonUtil {

}
