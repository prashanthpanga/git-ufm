package net.metrosystems.ufm.generalparameter.entity

import java.sql.{ ResultSet, SQLException, Types }

import scala.annotation.serializable
import scala.collection.mutable.{ HashMap, ListBuffer }

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp

@serializable
class SteeringParamTabGlue extends DBGlue[SteeringParamEntity] {
  def defaultMapping = (rs: ResultSet) => new SteeringParamEntity(rs.getBoolean("satIsOrderDay"), rs.getBoolean("satIsDeliveryDay"),
    rs.getBoolean("sunIsOrderDay"), rs.getBoolean("sunIsDeliveryDay"),
    rs.getBoolean("subsysArtNo"), rs.getBoolean("ediForDSD"), rs.getBoolean("noDeliveryOnHoliday99"), rs.getBoolean("noDeliveryOnHoliday"),rs.getBoolean("DispoDayHoliday99"),
    rs.getBoolean("articleLevel"), rs.getBoolean("dcLevel"), false, rs.getBoolean("satIsHolidayShift"), rs.getInt("COMS_ORDER_NUMBER"))

  val osGlue = new OrderSchemaGlue()

  /**
   * To load the existing SteeringParameters.
   */
  def loadSteeringParam(): SteeringParamEntity = {
    val con = RootApp.datasource.getConnection()
    var stpEntity = new SteeringParamEntity(false, false, false, false, false, false, false, false, false, false, false, false,false, 3)

    try {
      val stmnt = con.prepareStatement("select NAME, N_VALUE, C_VALUE from c02_parameters where name in ('DISPODAY_SATURDAY', 'DELIVERYDAY_SATURDAY', 'DISPODAY_SUNDAY', 'DELIVERYDAY_SUNDAY', 'SUBSYS_ARTICLE_NUMBER', 'SUPP_ASSIGNM_ARTICLE_LEVEL', 'SUPP_ASSIGNM_DC_LEVEL', 'EDI_FOR_DSD_ALLOW', 'NO_DELIVERY_ON99', 'NO_DELIVERY_ON_HOLIDAY','DISPODAY_HOLIDAY99','CONSIDER_SATURDAY_FOR_OPL_SHIFTING','COMS_ORDER_NUMBER')")
      val rs = stmnt.executeQuery()
      val param = new HashMap[String, Any]

      while (rs.next()) {
        val name = rs.getString("NAME")
        val nVal = rs.getObject("N_VALUE")
        val cVal = rs.getObject("C_VALUE")
        matchName(name, nVal, cVal, stpEntity)
      } //end of while
    } catch {
      case sqlE: SQLException => {
        log.error("Load SteeringParameters failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Load SteeringParameters failed:", e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try
    stpEntity
    stpEntity
  } //end of loadSteeringParam

  def save(entity: SteeringParamEntity) = {}

  /**
   * To save the given SteeringParam to the DB
   */
  def save(entity: SteeringParamEntity, changedAttrLi: ListBuffer[String]): Boolean = {
    val con = RootApp.datasource.getConnection()
    var isSaveSuccess = false

    try {
      var updateStmt = "update c02_parameters set N_VALUE = ? , C_VALUE = ? where name = ? "
      val pstmt = con.prepareStatement(updateStmt)
      var noOfUpdatedRec = 0

      if (entity.satIsOrderDay) {
        pstmt.setInt(1, 1)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "DISPODAY_SATURDAY")
      } else {
        pstmt.setInt(1, 0)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "DISPODAY_SATURDAY")
      }
      noOfUpdatedRec = pstmt.executeUpdate()

      if (entity.satIsDeliveryDay) {
        pstmt.setInt(1, 1)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "DELIVERYDAY_SATURDAY")
      } else {
        pstmt.setInt(1, 0)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "DELIVERYDAY_SATURDAY")
      }
      noOfUpdatedRec = pstmt.executeUpdate()

      if (entity.sunIsOrderDay) {
        pstmt.setInt(1, 1)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "DISPODAY_SUNDAY")
      } else {
        pstmt.setInt(1, 0)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "DISPODAY_SUNDAY")
      }
      noOfUpdatedRec = pstmt.executeUpdate()

      if (entity.sunIsDeliveryDay) {
        pstmt.setInt(1, 1)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "DELIVERYDAY_SUNDAY")
      } else {
        pstmt.setInt(1, 0)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "DELIVERYDAY_SUNDAY")
      }
      noOfUpdatedRec = pstmt.executeUpdate()

      if (entity.subsysArtNo) {
        pstmt.setInt(1, 1)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "SUBSYS_ARTICLE_NUMBER")
      } else {
        pstmt.setInt(1, 0)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "SUBSYS_ARTICLE_NUMBER")
      }
      noOfUpdatedRec = pstmt.executeUpdate()

      if (entity.articleLevel) {
        pstmt.setInt(1, 1)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "SUPP_ASSIGNM_ARTICLE_LEVEL")
      } else {
        pstmt.setInt(1, 0)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "SUPP_ASSIGNM_ARTICLE_LEVEL")
      }
      noOfUpdatedRec = pstmt.executeUpdate()

      if (entity.dcLevel) {
        pstmt.setInt(1, 1)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "SUPP_ASSIGNM_DC_LEVEL")
      } else {
        pstmt.setInt(1, 0)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "SUPP_ASSIGNM_DC_LEVEL")
      }
      noOfUpdatedRec = pstmt.executeUpdate()

      /* @toBeDone: need to analyse and save. */
      if (entity.ediForDSD) {
        pstmt.setNull(1, Types.INTEGER);
        pstmt.setString(2, "J")
        pstmt.setString(3, "EDI_FOR_DSD_ALLOW")
      } else {
        pstmt.setNull(1, Types.INTEGER);
        pstmt.setString(2, "N")
        pstmt.setString(3, "EDI_FOR_DSD_ALLOW")
      }
      noOfUpdatedRec = pstmt.executeUpdate()

      if (entity.noDeliveryOnHoliday99) {
        pstmt.setNull(1, Types.INTEGER);
        pstmt.setString(2, "J")
        pstmt.setString(3, "NO_DELIVERY_ON99")
      } else {
        pstmt.setNull(1, Types.INTEGER);
        pstmt.setString(2, "N")
        pstmt.setString(3, "NO_DELIVERY_ON99")
      }
      noOfUpdatedRec = pstmt.executeUpdate()

      if (entity.noDeliveryOnHoliday) {
        pstmt.setInt(1, 1)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "NO_DELIVERY_ON_HOLIDAY")
      } else {
        pstmt.setInt(1, 0)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "NO_DELIVERY_ON_HOLIDAY")
      }
      noOfUpdatedRec = pstmt.executeUpdate()
      
      if (entity.DispoDayHoliday99) {
        pstmt.setInt(1, 1)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "DISPODAY_HOLIDAY99")
      } else {
        pstmt.setInt(1, 0)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "DISPODAY_HOLIDAY99")
      }
      noOfUpdatedRec = pstmt.executeUpdate()
      
      if (entity.satIsHolidayShift) {
        pstmt.setInt(1, 1)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "CONSIDER_SATURDAY_FOR_OPL_SHIFTING")
      } else {
        pstmt.setInt(1, 0)
        pstmt.setNull(2, Types.VARCHAR)
        pstmt.setString(3, "CONSIDER_SATURDAY_FOR_OPL_SHIFTING")
      }
      noOfUpdatedRec = pstmt.executeUpdate()

      pstmt.setInt(1, entity.comsorder)
      pstmt.setNull(2, Types.VARCHAR)
      pstmt.setString(3, "COMS_ORDER_NUMBER")
      noOfUpdatedRec = pstmt.executeUpdate()

      isSaveSuccess = true

      /* Made separate call from UI			 
			 if(entity.isOrderSchemeExportRequired(changedAttrLi)) {			 
				doOrderSchemeExport				
			}*/
    } catch {
      case sqlE: SQLException => {
        log.error("Save SteeringParams failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Save SteeringParams failed:", e)
        throw e
      }
    } finally {
      log.info("Save SteeringParamEntity  status:" + isSaveSuccess)
      if (con != null) con.close()
    } //end of try

    isSaveSuccess
  } //end of save

  /**
   * To get the required DB value of a Selection date.
   */
  def getSelectionDate(sd: String): Int = {
    var sdt = 1
    if (sd.contains("2")) sdt = 2
    else if (sd.contains("3")) sdt = 3
    sdt
  }

  def loadAll() = List(loadSteeringParam)
  def save() = {}
  def load(id: Int) = loadSteeringParam
  def update(entity: SteeringParamEntity) = {}

  /* 
	 	@toBeDone: Any to Integer value conversion need to be refined. 
	 */
  def matchName(name: String, nValue: Any, cValue: Any, entiry: SteeringParamEntity): Any = name match {
    case "DISPODAY_SATURDAY" => {
      if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
        entiry.satIsOrderDay = true
      } else {
        entiry.satIsOrderDay = false
      }
    }
    case "DELIVERYDAY_SATURDAY" => {
      if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
        entiry.satIsDeliveryDay = true
      } else {
        entiry.satIsDeliveryDay = false
      }
    }
    case "DISPODAY_SUNDAY" => {
      if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
        entiry.sunIsOrderDay = true
      } else {
        entiry.sunIsOrderDay = false
      }
    }
    case "DELIVERYDAY_SUNDAY" => {
      if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
        entiry.sunIsDeliveryDay = true
      } else {
        entiry.sunIsDeliveryDay = false
      }
    }
    case "SUBSYS_ARTICLE_NUMBER" => {
      if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
        entiry.subsysArtNo = true
      } else {
        entiry.subsysArtNo = false
      }
    }
    case "SUPP_ASSIGNM_ARTICLE_LEVEL" => {
      if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
        entiry.articleLevel = true
      } else {
        entiry.articleLevel = false
      }
    }
    case "SUPP_ASSIGNM_DC_LEVEL" => {
      if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
        entiry.dcLevel = true
      } else {
        entiry.dcLevel = false
      }
    }
    case "EDI_FOR_DSD_ALLOW" => {
      if (cValue != null && (cValue == "Y" || cValue == "J")) {
        entiry.ediForDSD = true
      } else {
        entiry.ediForDSD = false
      }
    }
    case "NO_DELIVERY_ON99" => {
      if (cValue != null && (cValue == "Y" || cValue == "J")) {
        entiry.noDeliveryOnHoliday99_=(true)
      } else {
        entiry.noDeliveryOnHoliday99_=(false)
      }
    }
    case "NO_DELIVERY_ON_HOLIDAY" => {
      if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
        entiry.noDeliveryOnHoliday = true
      } else {
        entiry.noDeliveryOnHoliday = false
      }
    }
    case "DISPODAY_HOLIDAY99" => {
      if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
        entiry.DispoDayHoliday99 = true
      } else {
        entiry.DispoDayHoliday99 = false
      }
    }

    case "CONSIDER_SATURDAY_FOR_OPL_SHIFTING" => {
      if (nValue != null && (new Integer(nValue.toString()).intValue() == 1)) {
        entiry.satIsHolidayShift = true
      } else {
        entiry.satIsHolidayShift = false
      }
    }
    case "COMS_ORDER_NUMBER" => {
      if (nValue != null) {
        entiry.comsorder = new Integer(nValue.toString()).intValue()
      }

    }

  } //end of matchName

  /**
   * To get the count for  the existing SteeringParameters.
   */
  def countOrderSchemeHierarchyLeadtimeWeekFor(param: String, active: Int): Int = {
    var count = 0
    val con = RootApp.datasource.getConnection()
    var query = queryOSHierLeadtimeWeekFor(param)

    try {
      val stmnt = con.prepareStatement(query.toString())
      stmnt.setInt(1, active)
      stmnt.setDate(2, DateUtil.getCutOffDate)
      stmnt.setDate(3, DateUtil.getCutOffDate)

      val rs = stmnt.executeQuery()
      while (rs.next()) {
        count = rs.getInt("MYCOUNT")
      }

    } catch {
      case sqlE: SQLException => {
        log.error("Load countOrderSchemeHierarchyLeadtimeWeekFor failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Load countOrderSchemeHierarchyLeadtimeWeekFor failed:", e)
        throw e
      }
    } finally {
      log.info("Count for OSHierarchyLeadtime for param:[" + param + "] is" + count)
      if (con != null) con.close()
    } //end of try

    count
  } //end of loadSteeringParam

  /**
   * To get the query related to OSHierLeadtimeWeek
   */
  def queryOSHierLeadtimeWeekFor(paramName: String): StringBuffer = {
    var sbQuery = new StringBuffer()
    sbQuery.append("SELECT COUNT(*) AS MYCOUNT ");
    sbQuery.append("  FROM ZB_BEST_SCHEMA_HIER_LIEF_WO_XD oshltw, zb_best_schema_xd os ");

    var whereClause = paramName match {
      case "ORDERDAY_SATURDAY"    => " WHERE oshltw.kz_bestelltag_sa  = ? "
      case "ORDERDAY_SUNDAY"      => " WHERE oshltw.kz_bestelltag_so  = ? "
      case "DELIVERYDAY_SATURDAY" => " WHERE oshltw.kz_zweite_lief_sa = ? "
      case "DELIVERYDAY_SUNDAY"   => " WHERE oshltw.kz_zweite_lief_so = ? "
      case _                      => " Failed to prepare a where condition "
    } //end of match 

    sbQuery.append(whereClause + " AND oshltw.BEST_SCHEMA_XD_ID = os.BEST_SCHEMA_XD_ID ")
    sbQuery.append(" AND ((trunc( ? ) BETWEEN os.gueltig_ab AND os.gueltig_bis) OR os.gueltig_ab > trunc( ? )) ")

    sbQuery
  } //end of queryOSHierLeadtimeWeekFor

  /**
   * To get the status of a given parameter
   * which will check in c02_parameters table.
   */
  def getValue(paramName: String, isCharVal: Boolean = false): Boolean = {
    var isExists = false
    if (paramName != null && paramName.trim().nonEmpty) {
      val con = RootApp.datasource.getConnection()
      var stpEntity = new SteeringParamEntity(false, false, false, false, false, false, false, false, false, false, false, false,false, 3)

      try {
        val query = "select NAME, N_VALUE, C_VALUE from c02_parameters where name in ('" + paramName.trim() + "')"
        val stmnt = con.prepareStatement(query)
        log.debug("Query in getValue:" + query)

        val rs = stmnt.executeQuery()
        val param = new HashMap[String, Any]

        var nVal: Object = null
        var cVal: Object = null
        while (rs.next()) {
          nVal = rs.getObject("N_VALUE")
          cVal = rs.getObject("C_VALUE")
        } //end of while

        paramName match {
          case "EDI_EXPORT_ALLOW"     => if (cVal != null && (cVal == "Y" || cVal == "J")) isExists = true
          case "DELIVERYDAY_SATURDAY" => if (nVal != null && nVal.asInstanceOf[Int] == 1) isExists = true
          case _                      => isExists = false
        }

        isExists
      } catch {
        case sqlE: SQLException => {
          log.error("getValue is failed:", sqlE)
          throw sqlE
        }
        case e: Throwable => {
          log.error("getValue is failed:", e)
          throw e
        }
      } finally {
        if (con != null) con.close()
      } //end of try
    }
    isExists
  } //end of loadSteeringParam

  /**
   * To check the port values whether null values exists or not .
   */
  def checkPortValues(eksgId: Int): (Boolean, Boolean) = {
    var isNullExitsInPort1 = false
    var isNullExitsInPort2 = false

    val con = RootApp.datasource.getConnection()
    try {

      val stmnt = con.prepareStatement(portValueCheckQry)
      log.debug("Query in portValueCheckQry:" + portValueCheckQry)
      stmnt.setInt(1, eksgId)
      val rs = stmnt.executeQuery()
      while (rs.next()) {
        if (rs.getString("port1") == null) isNullExitsInPort1 = true
        if (rs.getString("port2") == null) isNullExitsInPort2 = true
      } //end of while
    } catch {
      case sqlE: SQLException => {
        log.error("checkPortValues is failed:", sqlE)
      }
      case e: Throwable => {
        log.error("checkPortValues is failed:", e)
      }
    } finally {
      if (con != null) con.close()
    } //end of try
    (isNullExitsInPort1, isNullExitsInPort2)
  } //end of checkPortValues

  val portValueCheckQry = """
    select distinct  port1, port2 from zb_projekte_xd where  status = 'IWO' and is_auto_exp_allowed = 1
        and (port1 is null or port2 is null)
        and eksg_xd_id = ?
"""

  /**
   * ******** case class for reference ********
   * case class SteeringParamEntity( var satIsOrderDay: JBoolean, var satIsDeliveryDay: JBoolean, var selectionDate: Integer,
   * var sunIsOrderDay: JBoolean, var sunIsDeliveryDay: JBoolean,
   * var subsysArtNo: JBoolean, var ediForDSD: JBoolean,
   * var articleLevel: JBoolean, var dcLevel:JBoolean, var canEdit: JBoolean) extends Persistable[SteeringParamEntity] {
   * val tablename = "c02_parameters"
   * }//end of SteeringParamVO
   *
   *
   *
   * select count(*) AS MYCOUNT
   * FROM ZB_BEST_SCHEMA_HIER_LIEF_WO_XD oshltw, zb_best_schema_xd os
   * where oshltw.kz_bestelltag_sa  = ?
   * AND oshltw.BEST_SCHEMA_XD_ID = os.BEST_SCHEMA_XD_ID
   * AND ((trunc( ? ) BETWEEN os.gueltig_ab AND os.gueltig_bis) OR os.gueltig_ab > trunc( ? ))
   *
   *
   *
   * ******** case class for reference *******
   */
}//end of SteeringParamTabGlue

