package net.metrosystems.ufm.changepassword.entity

import java.sql.ResultSet
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.web.RootApp
import java.sql.CallableStatement
import java.sql.Connection
import net.metrosystems.base.util.UFMLogger.log
import java.sql.SQLException
import scala.collection.mutable.ListBuffer
import java.sql.PreparedStatement
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.generalparameter.entity.PuarchaseAreaEntity
import net.metrosystems.base.web.ufmlogin.entity.UFMUserEntity
import net.metrosystems.ufm.generalparameter.entity.StoresEntity
import net.metrosystems.ufm.generalparameter.entity.SalesLineEntity
import net.metrosystems.base.web.ufmlogin.entity.UFMUserEntity
import net.metrosystems.ufm.common.user.UserRole

@serializable
class ChangePwdGlue(selEntity: ChangePwdEntity) extends DBGlue[ChangePwdEntity] {

  def defaultMapping = (rs: ResultSet) => ChangePwdEntity(rs.getString("userName"))

  def load(id: Int) = _load("", List(id)).head
  def save() = {}
  def save(entitiy: ChangePwdEntity) = {}
  def update(entity: ChangePwdEntity) = {}

  def loadAll() = _load("", Nil)

  /**
   * Getting login password of user
   */
  def getUserPassword() = {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var pwd = ""
    try {
      pStmt = con.prepareStatement("select password as pwd from c20_users where user_id = ?")
      pStmt.setString(1, selEntity.userId)
      rs = pStmt.executeQuery()
      if (rs.next()) pwd = rs.getString("pwd")
    } catch {
      case sqlE: SQLException => {
        log.error("getUserPassword is failed")
        throw sqlE
      }
      case th: Throwable => {
        log.error("getUserPassword is failed")
        throw th
      }
      case e: Exception => {
        log.error("getUserPassword is failed")
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    pwd
  }

  /**
   * To Change password of selected user
   */
  def changePassword(): (Boolean, String, HashMap[String, String]) = {
    log.info("Change password call in Glue")
    val con = RootApp.datasource.getConnection()
    var stmt: CallableStatement = null
    var result = false
    var mesg = HashMap[String, String]()
    var mesgKey = ""
    try {
      if (getPwChangedEarly(con)) {
        setCurrentUserInDB(con)
        stmt = con.prepareCall("{? = call C20K01.C20P10_Change_Passwd(?,?)}")
        stmt.registerOutParameter(1, java.sql.Types.NUMERIC)
        stmt.setString(2, selEntity.oldPassWord)
        stmt.setString(3, selEntity.newPassWord)
        stmt.execute()
        val returnVal = stmt.getInt(1)
        var errorMessage = ""
        returnVal match {
          case 0 => {
            log.info("Password changed. " + errorMessage + " ret = " + returnVal)
            result = true
          }
          case 7 => {
            errorMessage = "Password is not in accordance with conventions"
            log.error("Password change failed. " + errorMessage + " ret = " + returnVal)
            //errors.add(new Message(LogonErrorMessages.LOGONERRORMESSAGES_UNKNOWN_ERROR, new String[]{errorMessage})) 
            mesgKey = "chngPwdUnknowError"
            mesg = HashMap("error" -> errorMessage)
            result = false
          }
          case 3 => {
            errorMessage = "There is no user with the given old password"
            log.error("Password change failed. " + errorMessage + " ret = " + returnVal)
            //errors.add(new Message(LogonErrorMessages.LOGONERRORMESSAGES_UNKNOWN_ERROR, new String[]{errorMessage})) 
            mesgKey = "chngPwdUnknowError"
            mesg = HashMap("error" -> errorMessage)
            result = false
          }
          case 6 => {
            errorMessage = "The pass word is re used."
            log.debug("Password change failed - pwd reuse. ret = " + returnVal)
            //errors.add(new Message(LogonErrorMessages.LOGONERRORMESSAGES_PASSWORD_REUSE, null)) 
            mesgKey = "password_reuse"
            result = false
          }
          case _ => {
            errorMessage = "Unknown error when changing password"
            log.error("Password change failed. " + errorMessage + " ret = " + returnVal)
            // errors.add(new Message(LogonErrorMessages.LOGONERRORMESSAGES_UNKNOWN_ERROR, new String[]{errorMessage})) 
            mesg = HashMap("error" -> errorMessage)
            mesgKey = "chngPwdUnknowError"
            result = false
          }
        }

      } else mesgKey = ("pwdChngInFewDaysBack")

    } catch {
      case sqlE: SQLException => {
        log.error("changePassword is failed")
        throw sqlE
      }
      case th: Throwable => {
        log.error("changePassword is failed")
        throw th
      }
      case e: Exception => {
        log.error("changePassword is failed")
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    }
    (result, mesgKey, mesg)
  }

  /**
   * *
   * To check is Password change in Last Three day or not
   *
   */
  def getPwChangedEarly(con: Connection) = {
    var result = false
    var stmt: CallableStatement = null
    try {

      val strStmt = "declare ret number(1); " +
        "begin if  C20k01.C20P07_check_pwd_min_life_time (?) " +
        "then  " +
        "ret := 1; " +
        "else ret := 0; " +
        "end if; " +
        "? := ret; end;"

      stmt = con.prepareCall(strStmt)
      stmt.setString(1, selEntity.userId)
      stmt.registerOutParameter(2, java.sql.Types.NUMERIC)
      stmt.execute()
      // val retVal = stmt.getBigDecimal(2)
      result = if (stmt.getBigDecimal(2).intValue() == 1) true else false
    } catch {
      case sqlE: SQLException => {
        log.error("getPwChangedEarly is failed")
        throw sqlE
      }
      case th: Throwable => {
        log.error("getPwChangedEarly is failed")
        throw th
      }
      case e: Exception => {
        log.error("getPwChangedEarly is failed")
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    }
    result
  }

  /**
   * Set the current user in the database. The current user is often
   * needed in the Shared Services/Common Services database functions.
   */
  def setCurrentUserInDB(con: Connection) {
    var stmt: CallableStatement = null
    try {
      stmt = con.prepareCall("{call C21K99.Set_User_Id(?)}")
      stmt.setString(1, selEntity.userId)
      stmt.execute()
    } catch {
      case sqlE: SQLException => {
        log.error("setCurrentUserInDB is failed")
        throw sqlE
      }
      case th: Throwable => {
        log.error("setCurrentUserInDB is failed")
        throw th
      }
      case e: Exception => {
        log.error("setCurrentUserInDB is failed")
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    }
  }

  /** getting user Responsible SL/Puar/Stores information */
  def getUserResData(userEnty: UFMUserEntity) = {
    val con = RootApp.datasource.getConnection()
    try {
      addSalesLines(con, userEnty)
      addPuars(con, userEnty)
      addStores(con, userEnty)

    } catch {
      case sqlE: SQLException => {
        log.error("getUserPassword is failed")
        throw sqlE
      }
      case th: Throwable => {
        log.error("getUserPassword is failed")
        throw th
      }
      case e: Exception => {
        log.error("getUserPassword is failed")
        throw e
      }
    } finally {
      if (con != null) con.close()
    }
    userEnty
  }

  def addSalesLines(con: Connection, ufmUsrEnty: UFMUserEntity) = {
    var addSLsPStmt: PreparedStatement = null
    var rs: ResultSet = null
    val rsltSlList = ListBuffer[SalesLineEntity]()
    var slsParam = ""
    val sls = (ufmUsrEnty.roles.contains(UserRole.ADMIN.toString)
      || ufmUsrEnty.roles.contains(UserRole.SC.toString)) match {
        case true => getAdminSLs(con, false)
        case false => checkUserLevelData(con, ufmUsrEnty, "VL", "ZB")
      }
    sls.foreach(sl => slsParam = slsParam + sl.toString + ",")
    slsParam = (slsParam.length() >= 2) match {
      case true => slsParam.substring(0, slsParam.length() - 1)
      case false => log.error("Error occured"); ""
    }
    try {
      addSLsPStmt = con.prepareStatement(addSLsQry(slsParam))
      rs = addSLsPStmt.executeQuery()
      while (rs.next()) {
        val slEnty = SalesLineEntity(rs.getInt(1), rs.getInt(2), (rs.getInt(17)) match { case 1 => true; case _ => false }, (rs.getInt(18)) match { case 1 => true; case _ => false }, None, false, rs.getInt(6))
        rsltSlList.+=(slEnty)
      }
    } catch {
      case e: Exception => log.error("Add sales line ",e)
    } finally {
      if (addSLsPStmt != null) addSLsPStmt.close()
    }
    ufmUsrEnty.responsibleSLs.++=(rsltSlList)
  }

  def getAdminSLs(con: Connection, activSLsOnly: Boolean) = {
    var getSLsPStmt: PreparedStatement = null
    val rsltList = ListBuffer[Int]()
    var rs: ResultSet = null
    try {
      getSLsPStmt = con.prepareStatement(getAdminSLsQry(activSLsOnly))
      rs = getSLsPStmt.executeQuery()
      while (rs.next()) rsltList.+=(rs.getInt(1))
    } catch {
      case e: Exception => log.error("Error at getAdminSLs",e)
    } finally {
      if (getSLsPStmt != null) getSLsPStmt.close()
    }
    rsltList
  }

  def addStores(con: Connection, ufmUsrEnty: UFMUserEntity) = {
    val stores = checkUserLevelData(con, ufmUsrEnty, "BKZ", "ZB")
    var getStoresPStmt: PreparedStatement = null
    val storesList = ListBuffer[StoresEntity]()
    var rs: ResultSet = null
    var storesParam = ""
    stores.foreach(st => storesParam = storesParam + st.toString + ",")
    storesParam = (storesParam.length() >= 2) match {
      case true => storesParam.substring(0, storesParam.length() - 1)
      case false => log.error("Error occured"); ""
    }
    try {
      getStoresPStmt = con.prepareStatement(getStoresQry(storesParam))
      rs = getStoresPStmt.executeQuery()
      while (rs.next()) {
        val stEnty = StoresEntity()
        stEnty.storeNr_=(rs.getInt(1))
        stEnty.storeName_=(rs.getString(2))
        stEnty.hierNr_=(rs.getInt(3))
        //stEnty.deliverySplitPossible_=((rs.getInt(4)) match { case 1 => true; case _ => false })
        storesList.+=(stEnty)
      }
    } catch {
      case e: Exception => log.error("Error occured in addStores :",e)
    } finally {
      if (getStoresPStmt != null) getStoresPStmt.close()
    }
    ufmUsrEnty.responsibleStores.++=(storesList)
  }
  //WHG ZB
  def checkUserLevelData(con: Connection, ufmUsrEnty: UFMUserEntity, level: String, application: String) = {
    var chkLvlPStmt: PreparedStatement = null
    val rsltList = ListBuffer[Int]()
    var rs: ResultSet = null
    try {
      chkLvlPStmt = con.prepareStatement(checkUserLevelDataQry(level))
      chkLvlPStmt.setString(1, level)
      chkLvlPStmt.setString(2, application)
      chkLvlPStmt.setString(3, application)
      chkLvlPStmt.setString(4, ufmUsrEnty.userId + "%")
      rs = chkLvlPStmt.executeQuery()
      while (rs.next()) rsltList.+=(rs.getInt(1))
    } catch {
      case e: Exception => log.error("Error at checkUserLevelData ",e)
    } finally {
      if (chkLvlPStmt != null) chkLvlPStmt.close()
    }
    rsltList
  }

  def addPuars(con: Connection, ufmUsrEnty: UFMUserEntity) = {
    var rs: ResultSet = null
    var getPuarPStmt: PreparedStatement = null
    val rsltPuarList = ListBuffer[PuarchaseAreaEntity]()
    var puarParam = ""
    val puarList = (ufmUsrEnty.roles.contains(UserRole.ADMIN.toString) || ufmUsrEnty.roles.contains(UserRole.SC.toString)) match {
      case true => getAdminPuars(con)
      case false => {
        rs = con.prepareStatement("SELECT a.c_value  FROM c02_parameters a where a.structure = 'GLOBAL' and a.user_id = 'ALL' and a.name = 'MD_PLUS'").executeQuery()
        val mdPlus = if (rs.next())
          (rs.getString(1) != null && rs.getString(1).trim().equals("YES")) match { case true => "NA"; case _ => "MA" }
        else ""
        checkUserLevelPuarData(con, ufmUsrEnty, "EKSG", mdPlus)
      }
    }
    try {
      puarList.foreach(puar => puarParam = puarParam + puar.toString + ",")
      puarParam = (puarParam.length() >= 2) match {
        case true => puarParam.substring(0, puarParam.length() - 1)
        case false => log.error("Error occured"); ""
      }
      getPuarPStmt = con.prepareStatement(getPuarListQry(puarParam))
      rs = getPuarPStmt.executeQuery()
      while (rs.next()) {
        /*None,rs.getInt(1),(rs.getInt()) match{case 1 => true;case _ => false},
            (rs.getInt()) match{case 1 => true;case _ => false},(rs.getInt()) match{case 1 => true;case _ => false},
            (rs.getInt()) match{case 1 => true;case _ => false},(rs.getInt()) match{case 1 => true;case _ => false},
            rs.getInt(),rs.getInt(),rs.getInt()*/
        val puarEnty = PuarchaseAreaEntity(None, rs.getInt(1), false, false, false, false, false, 0, 0, 0, false,"",false,false,false,false,false,false,false,false)
        rsltPuarList.+=(puarEnty)
      }
    } catch {
      case e: Exception => {
       log.error("Error at addPuars ",e)
      }
    } finally {
      if (getPuarPStmt != null) getPuarPStmt.close()
    }
    ufmUsrEnty.responsiblePUARs.++=(rsltPuarList)
  }

  def getAdminPuars(con: Connection) = {
    val rsltList = ListBuffer[Int]()
    var rs: ResultSet = null
    try {
      rs = con.prepareStatement("select eksg from ZB_EKSG_XD order by eksg").executeQuery()
      while (rs.next()) rsltList.+=(rs.getInt(1))
    } catch {
      case e: Exception => log.error("Error at getAdminPuars ",e)
    } finally {
      if (rs != null) rs.close()
    }
    rsltList
  }

  def checkUserLevelPuarData(con: Connection, ufmUsrEnty: UFMUserEntity, level: String, application: String) = {
    var chkPuarPStmt: PreparedStatement = null
    val rsltList = ListBuffer[Int]()
    var rs: ResultSet = null
    try {
      chkPuarPStmt = con.prepareStatement(checkkUserLevelPuarQry)
      chkPuarPStmt.setString(1, level)
      chkPuarPStmt.setString(2, application)
      chkPuarPStmt.setString(3, application)
      chkPuarPStmt.setString(4, ufmUsrEnty.userId + "%")
      rs = chkPuarPStmt.executeQuery()
      while (rs.next()) rsltList.+=(rs.getInt(1))
    } catch {
      case e: Exception => log.error("Error at checkUserLevelPuarData ",e)
    } finally {
      if (chkPuarPStmt != null) chkPuarPStmt.close()
    }
    rsltList
  }

  def getPuarListQry(puarParam: String) = {
    """
		  select * from (SELECT EKSG,EKSG as EKSG_PK, GUELTIG_AB,GUELTIG_AB as GUELTIG_AB_PK, GUELTIG_BIS, ZEK_NAME, ZEK_RESRT, ZEK_LEITR, EKSG_BEZ, AUSSCHL_NEU_LIST, ERST_DAT, LETZ_AEND_DAT, ERST_PERS_NR, AEND_PERS_NR FROM RT_EKSG) where eksg in(""" + puarParam + """) and sysdate between gueltig_ab and gueltig_bis
	"""
  }

  val checkkUserLevelPuarQry = """
    SELECT to_char(value) EKSG
		  FROM (SELECT VALUE,  
		               DECODE(MIN(priv_update),-1,0, MAX(priv_update)) PRIV_UPDATE,  
		               DECODE(MIN(priv_insert),-1,0, MAX(priv_insert)) PRIV_INSERT,  
		               DECODE(MIN(priv_delete),-1,0, MAX(priv_delete)) PRIV_DELETE,  
		               DECODE(MIN(priv_display),-1,0, MAX(priv_display)) PRIV_DISPLAY
		          FROM (SELECT /*+ ORDERED INDEX (REF) */  
	                           REF.EKSG VALUE, 
		                       ULD.priv_update, 
		                       ULD.priv_insert, 
		                       ULD.priv_delete, 
		                       ULD.priv_display 
		                  FROM (SELECT value, 
		                               a.priv_update,  
		                               a.priv_insert, 
		                               a.priv_delete, 
		                               a.priv_display 
		                          FROM C20_USR_Level_Data a , c20_level_sources b 
		                         WHERE lower(b.name)            = lower(?) 
		                           AND b.aln_application_id     = ? 
		                           AND a.LSE_ALN_application_id = ? 
		                           AND a.LSE_level_nr           = b.level_nr 
		                           AND lower(USR_user_id) like lower(?)) ULD, 
		                       RT_C_EKSG REF WHERE (ULD.VALUE=REF.EKSG or ULD.value IS NULL)) 
		        GROUP BY value) 
		 WHERE priv_display > 0 OR priv_insert > 0 OR priv_delete > 0 OR priv_update > 0
    """
  def checkUserLevelDataQry(level: String) = {
    val (selectClause, joinClause) = level.toUpperCase() match {
      case "VL" => (" REF.vl VALUE, ", " RT_C_VL2 REF WHERE (uld.VALUE = REF.vl OR uld.VALUE IS NULL))")
      case "BKZ" => (" REF.bkz VALUE, ", """
    		           zb_rt_bkz2_view REF WHERE (uld.VALUE = REF.bkz OR uld.VALUE IS NULL)  
			           AND TRUNC(SYSDATE) BETWEEN REF.gueltig_ab AND REF.gueltig_bis  
			           AND  kz_bkz_art = 0 
			           AND  kz_wws != 899 
			           AND  NVL(kz_schliessung, 0) = 0) """)
      case "WHG" => (" REF.whg VALUE, ", " RT_C_WHG REF WHERE (uld.VALUE = REF.whg OR uld.VALUE IS NULL) )")
      case _ => log.error("Not a valid level"); ("", "")
    }
    """
    SELECT to_char(value) value
		  FROM (SELECT VALUE,  
		               DECODE(MIN(priv_update),-1,0, MAX(priv_update)) PRIV_UPDATE,  
		               DECODE(MIN(priv_insert),-1,0, MAX(priv_insert)) PRIV_INSERT,  
		               DECODE(MIN(priv_delete),-1,0, MAX(priv_delete)) PRIV_DELETE,  
		               DECODE(MIN(priv_display),-1,0, MAX(priv_display)) PRIV_DISPLAY 
		          FROM (SELECT """ +
      selectClause +
      """    ULD.priv_update, 
		                       ULD.priv_insert, 
		                       ULD.priv_delete, 
		                       ULD.priv_display  
		                  FROM (SELECT value, 
		                               a.priv_update,  
		                               a.priv_insert, 
		                               a.priv_delete, 
		                               a.priv_display  
		                          FROM C20_USR_Level_Data a , c20_level_sources b  
		                         WHERE lower(b.name)            = lower(?) 
		                           AND b.aln_application_id     = ? 
		                           AND a.LSE_ALN_application_id = ? 
		                           AND a.LSE_level_nr           = b.level_nr 
		                           AND lower(USR_user_id) like lower(?)) ULD, """ +
      joinClause +
      """   GROUP BY value) 
		 WHERE priv_display > 0 OR priv_insert > 0 OR priv_delete > 0 OR priv_update > 0
    """
  }
  def getStoresQry(storesParam: String) = {
    """
    select  bkz, bname,hier_lfd  from (SELECT distinct bkz, bname,hier_lfd FROM zb_rt_bkz2_view
		  WHERE trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis
		  	AND NVL(kz_schliessung,0) = 0
		  	AND NVL(kz_bkz_art,0) = 0
		  	AND bkz != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE',555 ) )
		  where bkz in(""".concat(storesParam).concat(")")
  }

  def addSLsQry(slParam: String) = {
    """
	select * from (SELECT VL,VL as VL_PK, GUELTIG_AB, GUELTIG_AB as GUELTIG_AB_PK, GUELTIG_BIS, HIER_LFD, VL_BEZ, KZ_WWS, KZ_APPLIKATION, ERST_DAT, LETZ_AEND_DAT, ERST_PERS_NR, AEND_PERS_NR, LAND_SL, SPRACH_KZ   FROM RT_VL2 WHERE KZ_WWS != 899) sl,ZB_VL slu
		  where sl.hier_lfd=slu.hier_lfd
		  and (slu.kz_aktiv=1 or slu.kz_mgl=1)
		  and sl.vl_pk in(""" + slParam + """)
		  and sysdate between sl.gueltig_ab and sl.gueltig_bis
    """
  }

  def getAdminSLsQry(activSLsOnly: Boolean) = {
    """
	  select sl.vl 
        from 
          ZB_VL slUsed,
          (SELECT VL,VL as VL_PK, GUELTIG_AB, GUELTIG_AB as GUELTIG_AB_PK, GUELTIG_BIS, HIER_LFD, VL_BEZ, KZ_WWS, KZ_APPLIKATION, ERST_DAT, LETZ_AEND_DAT, ERST_PERS_NR, AEND_PERS_NR, LAND_SL, SPRACH_KZ   FROM RT_VL2 WHERE KZ_WWS != 899) sl
        where
          slUsed.hier_lfd=sl.hier_lfd
          and sysdate between sl.gueltig_ab and sl.gueltig_bis
    """.concat(activSLsOnly match {
      case true => " and slUsed.kz_aktiv =1 "
      case false => " "
    }).concat(" order by sl.vl ")
  }

}
