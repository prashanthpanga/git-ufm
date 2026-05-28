package net.metrosystems.base.web.ufmlogin.entity

import net.metrosystems.base.persistence.DBGlue
import java.sql.ResultSet
import net.metrosystems.base.web.RootApp
import java.sql.PreparedStatement
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants
import com.sun.xml.internal.ws.resources.ClientMessages
import java.sql.SQLException
import java.sql.CallableStatement
import java.sql.Connection
import scala.util.Properties
import scala.util.Properties
import scala.util.Properties
import java.sql.Driver
import java.util.Properties
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.generalparameter.entity.StoresEntity
import net.metrosystems.ufm.generalparameter.entity.SalesLineEntity
import net.metrosystems.ufm.generalparameter.entity.PuarchaseAreaEntity
import scala.collection.mutable.HashSet
import net.metrosystems.base.web.login.User
import net.metrosystems.base.util.DateUtil
@serializable
class UFMLoginGlue extends DBGlue[UFMUserEntity] {
  def defaultMapping = (rs: ResultSet) => UFMUserEntity()

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: UFMUserEntity) = {}
  def update(entity: UFMUserEntity) = {}
  def loadAll = _load("", Nil)

  def validateUser(givenUserName: String, givenPwd: String, feedbackMsgs: ListBuffer[String]): UFMUserEntity = {
    val con = RootApp.datasource.getConnection()
    var con1: Connection = null
    var regUsersPStmt: PreparedStatement = null
    val usrEnty = User("", "", "", 0)
    val ufmUsrEnty = UFMUserEntity()
    try {
      regUsersPStmt = con.prepareStatement(getRegUsersInfoQry)
      regUsersPStmt.setString(1, givenUserName)
      regUsersPStmt.setString(2, givenUserName)
      val rs = regUsersPStmt.executeQuery()
      (rs.next() && rs.getString(1) != null && !rs.getString(1).trim().equals("")) match {
        case true => {
          usrEnty.userId_=(rs.getString(1))
          usrEnty.pwd_=(rs.getString(4))
          usrEnty.name_=(rs.getString(7))
          usrEnty.shortUserId_=(rs.getString(2))
          usrEnty.email_=(rs.getString(8))
          usrEnty.accStatus_=(rs.getString(9).trim())
          //set other optional properties
        }
        case false => {
          log.debug("User not found. Authentication defeated.")
          feedbackMsgs.+=(RootAppConstants.USER_NOT_FOUND)
          return null
        }
      }
      (RootAppConstants.ACC_STATUS_EXPIRED.equalsIgnoreCase(usrEnty.accStatus)) match {
        case true => {
          //show feedback msg with content (RootAppConstants.LOGONERRORMESSAGES_PASSWORD_EXPIRED)
          ufmUsrEnty.logonRslt_=(RootAppConstants.LOGON_STATUS_NEW)
        }
        case false => ufmUsrEnty.logonRslt_=(RootAppConstants.LOGON_STATUS_OK)
      }
      val encryptedPwd = getEncryptedPwd(con, usrEnty.userId, usrEnty.pwd, givenPwd, RootAppConstants.ENCRYPT_TYPE_LOGON)
      val dbUrl = con.getMetaData().getURL()
      val drv: Driver = new oracle.jdbc.OracleDriver()
      val props = new Properties()
      props.put("user", usrEnty.userId)
      props.put("password", encryptedPwd)
      
      ufmUsrEnty.userId_=(usrEnty.userId)
      ufmUsrEnty.pwdAge_=(1)
      ufmUsrEnty.userRealname_=(usrEnty.name)
      ufmUsrEnty.attribs.put("EMAIL", usrEnty.email)
      /*ufmUsrEnty.userRealname_=(usrEnty.name)
      //ufmUsrEnty.logonRslt_=(RootAppConstants.LOGON_STATUS_OK)
      ufmUsrEnty.attribs.put("EMAIL", usrEnty.email)
      val usrRoles = getPhysicalRoles(con, givenUserName)
      usrRoles.foreach(role => {
        role.toUpperCase() match {
          case "BKZ" => {
            ufmUsrEnty.addRole(RootAppConstants.USER_ROLE_STORE)
            ufmUsrEnty.addRole(role)
          }
          case "SC" => {
            ufmUsrEnty.addRole(RootAppConstants.USER_ROLE_SUPPLYCHAIN)
            ufmUsrEnty.addRole(role)
          }
          case "BKZ2" => {
            // add assigned WHGs
            addWHGs(con, ufmUsrEnty)
            ufmUsrEnty.addRole(role)
          }
          case _ => ufmUsrEnty.addRole(role)
        }
      })
      // add assigned saleslines
      addSalesLines(con, ufmUsrEnty)
      // add assigned stores
      addStores(con, ufmUsrEnty)
      // add assigned puars
      addPuars(con, ufmUsrEnty)*/
      log.debug("User authenticated.")
      
      con1 = drv.connect(dbUrl, props)

    } catch {
      case sqle: SQLException => {
        val sqlErr = parseOracleException(sqle)
        sqlErr match {
          case RootAppConstants.EXCEPTION_ORA_01017 => {
            val encPwd = getEncryptedPwd(con, usrEnty.userId, usrEnty.pwd, givenPwd, RootAppConstants.ENCRYPT_TYPE_NORMAL)
            usrEnty.pwd.equalsIgnoreCase(encPwd) match {
              case true => {
                feedbackMsgs.+=(RootAppConstants.LOGONERROR_PASSWORD_EXPIRED)
                ufmUsrEnty.logonRslt_=(RootAppConstants.LOGON_STATUS_EXPIRED)
              }
              case false => {
                feedbackMsgs.+=(RootAppConstants.LOGONERROR_WRONG_PASSWORD)
                ufmUsrEnty.logonRslt_=(RootAppConstants.LOGON_STATUS_WRONGPWD)
              }
            }
          }
          case RootAppConstants.EXCEPTION_ORA_28000 => {
            feedbackMsgs.+=(RootAppConstants.LOGONERROR_ACCOUNT_LOCKED)
            ufmUsrEnty.logonRslt_=(RootAppConstants.LOGON_STATUS_LOCKED)
          }
          case RootAppConstants.EXCEPTION_ORA_28001 => {
            feedbackMsgs.+=(RootAppConstants.LOGONERROR_PASSWORD_EXPIRED)
            ufmUsrEnty.logonRslt_=(RootAppConstants.LOGON_STATUS_EXPIRED)
          }
          case _ => {
            log.error("Error at validateUser ",sqle)
            feedbackMsgs.+=(RootAppConstants.LOGONERROR_UNKNOWN_ERROR)
            ufmUsrEnty.logonRslt_=(RootAppConstants.LOGON_STATUS_UNKNOWN)
            ufmUsrEnty.errorMsg = sqle.getMessage()
          }
        }
        
      }
      case e: Exception => {
        log.error("Error at validateUser ",e)
        throw new RuntimeException(e)
      }
    } finally {
      if (regUsersPStmt != null) regUsersPStmt.close()
      if (con1 != null) con1.close()
      if (con != null) con.close()
    }
    ufmUsrEnty
  }

  def getPhysicalRoles(con: Connection, usrName: String) = {
    var pStmt: PreparedStatement = null
    val physicalRoles = HashSet[String]()
    var (dbUsrId, dbUsrName) = ("", "")
    var rs: ResultSet = null
    try {
      pStmt = con.prepareStatement(getRegUsersInfoQry)
      pStmt.setString(1, usrName)
      pStmt.setString(2, usrName)
      rs = pStmt.executeQuery()
      (rs.next() && rs.getString(1) != null && !rs.getString(1).trim().equals("")) match {
        case true => {
          dbUsrId = rs.getString(1)
          dbUsrName = rs.getString(7)
        }
        case false => {
          log.debug("User not found. Authentication defeated.")
          //return null
        }
      }

      pStmt = con.prepareStatement(getPhysicalRolesQry)
      pStmt.setString(1, dbUsrId)
      rs = pStmt.executeQuery()
      while (rs.next()) physicalRoles.+=(rs.getString(3))
      log.debug("hinzugefugt: " + dbUsrName)
    } catch {
      case e: Exception => log.error("Error at getPhysicalRoles ",e)
    } finally {
      if (pStmt != null) pStmt.close()
    }
    physicalRoles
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

  def addWHGs(con: Connection, ufmUsrEnty: UFMUserEntity) = {
    val whgs = checkUserLevelData(con, ufmUsrEnty, "WHG", "ZB")
    ufmUsrEnty.responsibleWHGs.++=(whgs)
  }

  def addSalesLines(con: Connection, ufmUsrEnty: UFMUserEntity) = {
    var addSLsPStmt: PreparedStatement = null
    var rs: ResultSet = null
    val rsltSlList = ListBuffer[SalesLineEntity]()
    var slsParam = ""
    val sls = (ufmUsrEnty.hasRole(RootAppConstants.USER_ROLE_ADMIN)
      || ufmUsrEnty.hasRole(RootAppConstants.USER_ROLE_SUPPLYCHAIN)) match {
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
      case e: Exception => log.error("Error at addSalesLines ",e)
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
      case e: Exception => log.error("Error at getAdminSLs ",e)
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
        stEnty.deliverySplitPossible_=((rs.getInt(4)) match { case 1 => true; case _ => false })
        storesList.+=(stEnty)
      }
    } catch {
      case e: Exception => log.error("Error at addStores ",e)
    } finally {
      if (getStoresPStmt != null) getStoresPStmt.close()
    }
    ufmUsrEnty.responsibleStores.++=(storesList)
  }

  def addPuars(con: Connection, ufmUsrEnty: UFMUserEntity) = {
    var rs: ResultSet = null
    var getPuarPStmt: PreparedStatement = null
    val rsltPuarList = ListBuffer[PuarchaseAreaEntity]()
    var puarParam = ""
    val puarList = (ufmUsrEnty.hasRole(RootAppConstants.USER_ROLE_ADMIN) || ufmUsrEnty.hasRole("SC") || ufmUsrEnty.hasRole(RootAppConstants.USER_ROLE_SUPPLYCHAIN)) match {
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
        val puarEnty = PuarchaseAreaEntity(None, rs.getInt(1), false, false, false, false, false, 0, 0, 0, false,"",false,false,false,false,false,false,false, false)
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

  def unlockPreOrdForUser(con: Connection, ufmUsrEnty: UFMUserEntity) {
    var pStmt: PreparedStatement = null
    try {
      val userId = ufmUsrEnty.userId
      pStmt = con.prepareStatement(unlockPreOrdForUserQry)
      pStmt.setString(1, (userId != null) match { case true => (userId.length() < 12) match { case true => userId; case false => userId.substring(0, 11) }; case false => "" })
      pStmt.executeUpdate()
    } catch {
      case e: Exception => log.error("Error at unlockPreOrdForUser ",e)
    } finally {
      if (pStmt != null) pStmt.close()
    }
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

  /**
   *
   */
  def parseOracleException(e: Exception): String = {
    val eMsg = e.getMessage()
    val msgTokens = eMsg.split(":")
    (msgTokens.length >= 1) match {
      case true => {
        (msgTokens(0).toUpperCase().startsWith("ORA-")) match {
          case true => msgTokens(0).toUpperCase().split("-")(1)
          case false => msgTokens(0).toUpperCase()
        }
      }
      case false => "NN"
    }
  }
  /**
   * returns the encrypted pwd based on given user id and pwd
   */
  def getEncryptedPwd(con: Connection, userId: String, encrytPwd:String, plainPwd: String, encryptTyp: String) = {
    var cStmt: CallableStatement = null
    var encryptedPwd = ""
    try {
      if(encrytPwd.length() ==16) cStmt = con.prepareCall("{? = call C20K09.C20P91_Cryptify_Passwd(?, ?, ?)}")
      else cStmt = con.prepareCall("{? = call C20K09.C20P91_Cryptify_Passwd_New(?, ?, ?)}")
        
      log.debug("getEncryptedPwd")
      cStmt.registerOutParameter(1, java.sql.Types.VARCHAR)
      cStmt.setString(2, userId)
      cStmt.setString(3, plainPwd)
      cStmt.setString(4, encryptTyp)

      cStmt.execute()
      encryptedPwd = cStmt.getString(1)
    } catch {
      case sqlE: SQLException => {
        log.error("getEncryptedPwd() call failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("getEncryptedPwd() call failed")
        throw e
      }
    } finally {
      if (cStmt != null) cStmt.close()
    }
    encryptedPwd
  }
  /**Auto Export related calls*/
   /* 
 *  getting information of getAutoExpFlag status for automatic export  
*/ 
  def isAutoExportJobStarted(): (Boolean) = {
    val con = RootApp.datasource.getConnection()
    var isAutoExportJobStarted = false
    var pStmt: PreparedStatement = null
    try {
        pStmt = con.prepareStatement("select distinct * from autoexp" )
        
        val rs = pStmt.executeQuery()
        if (rs.next()) {
          if (rs.getInt(1) == 1) isAutoExportJobStarted = true
        }
    } catch {
      case e: Exception => log.error("Error at getAutoExpFlag ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
    (isAutoExportJobStarted)
  }
  
  
  /* 
 *  getting information of getAutoExpFlag status for automatic export  
*/ 
  def updateAutoExpFlag(value:Int):Unit =  {
    val con = RootApp.datasource.getConnection()
    var pStmt: PreparedStatement = null
    try {
        pStmt = con.prepareStatement("update  autoexp  set autoExpFlag = ? " )
        pStmt.setInt(1, value)
        pStmt.executeUpdate()
       
    } catch {
      case e: Exception => log.error("Error at updateAutoExpFlag ", e)
    } finally {
      if (pStmt != null) pStmt.close()
      if (con != null) con.close()
    }
  }

  
  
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

  def getStoresQry(storesParam: String) = {
    """
    select * from (SELECT * FROM zb_rt_bkz2_view
		  WHERE trunc(sysdate) BETWEEN gueltig_ab AND gueltig_bis
		  	AND NVL(kz_schliessung,0) = 0
		  	AND NVL(kz_bkz_art,0) = 0
		  	AND bkz != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE',555 ))
		  where bkz in(""".concat(storesParam).concat(")")
  }

  def getPuarListQry(puarParam: String) = {
    """
		  select * from (SELECT EKSG,EKSG as EKSG_PK, GUELTIG_AB,GUELTIG_AB as GUELTIG_AB_PK, GUELTIG_BIS, ZEK_NAME, ZEK_RESRT, ZEK_LEITR, EKSG_BEZ, AUSSCHL_NEU_LIST, ERST_DAT, LETZ_AEND_DAT, ERST_PERS_NR, AEND_PERS_NR FROM RT_EKSG) where eksg in(""" + puarParam + """) and sysdate between gueltig_ab and gueltig_bis
	"""
  }

  val unlockPreOrdForUserQry =
    """
  	UPDATE zb_lief_bestellung stock_art SET stock_art.pers_nr_sperr = ''
	WHERE stock_art.pers_nr_sperr = ?
  """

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

  val getPhysicalRolesQry =
    """
    select * from (select cf.aln_application_id aln_application_id, 
       cf.function_id function_id,
       cf.name name,
       cuf.usr_user_id user_id
       from c20_functions cf, c20_user_functions cuf
       where cf.function_id = cuf.ftn_function_id
       and cf.aln_application_id = 'ZB'
       AND cuf.ftn_aln_application_id = 'ZB')
       where lower(user_id) = lower(?)
    """

  val getRegUsersInfoQry = """
    select DISTINCT 
		 cu.user_id ,    
         nvl(substr(cu.USER_ID, 1, instr(cu.user_id,'_')-1 ), cu.user_id)  short_user_id
         , psl_personal_id
         , cu.password
         , cp.name name
         , cp.first_name fname
         , cp.first_name || ' ' || cp.name fullname 
         , cp.email email
         , dbu.account_status, dbu.expiry_date, dbu.created, dbu.lock_date 
    from c20_users cu, c20_personnel cp, C20_USER_FUNCTIONS cuf, dba_users dbu
    where cu.psl_personal_id = cp.personal_id
    and cuf.USR_USER_ID = cu.USER_ID
    and cuf.FTN_ALN_APPLICATION_ID = 'ZB'
    and dbu.username = cu.user_id
    and (lower(nvl(substr(cu.USER_ID, 1, instr(cu.user_id,'_')-1 ), cu.user_id)) = lower(?) 
    or lower(cu.user_id) = lower(?))
    """
}