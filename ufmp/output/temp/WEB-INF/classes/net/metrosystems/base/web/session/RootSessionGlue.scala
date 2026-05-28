package net.metrosystems.base.web.session

import java.sql.ResultSet
import java.sql.SQLException
import scala.annotation.serializable
import scala.collection.immutable.HashMap
import scala.collection.mutable.ListBuffer
import com.google.gson.Gson
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.common.masterdata.EksgVo
import net.metrosystems.ufm.common.user.UserEntity
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.userroleaccess.UserRoleAccessUtil
import scala.beans.BeanProperty
import java.sql.PreparedStatement

/**
 * To load the session variables from the DB, based on given queries.
 */
@serializable
class RootSessionGlue extends DBGlue[SessionEntity] {

  /* Required queries to be executed, to get the related values */
  private val qryDbColumnExists = """select table_name as VALUE from all_tab_columns where upper(table_name) = upper(?) and upper(column_name)=upper(?) """
  val puarQuery = " SELECT EKSG VALUE FROM ZB_EKSG_XD ORDER BY VALUE "
  val whiteListPuarQuery = " SELECT EKSG VALUE FROM ZB_EKSG_XD where dsd_supp_whitelist =1 ORDER BY VALUE "

  private val preferredPuarQuery = """
                SELECT VALUE
                FROM (SELECT VALUE,   
                       DECODE(MIN(priv_update),-1,0, MAX(priv_update)) PRIV_UPDATE,   
                       DECODE(MIN(priv_insert),-1,0, MAX(priv_insert)) PRIV_INSERT,   
                       DECODE(MIN(priv_delete),-1,0, MAX(priv_delete)) PRIV_DELETE,   
                       DECODE(MIN(priv_display),-1,0, MAX(priv_display)) PRIV_DISPLAY 
                  FROM (SELECT /* ORDERED INDEX (REF) */   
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
                                 WHERE lower(b.name)            = lower('EKSG')  
                                   AND b.aln_application_id     = 'NA'   -- Unterscheidung je nach Umgebung: bei CB 'MA', bei MD 'NA'
                                   AND a.LSE_ALN_application_id = 'NA'   -- Unterscheidung je nach Umgebung: bei CB 'MA', bei MD 'NA'
                                   AND a.LSE_level_nr           = b.level_nr  
                                   AND lower(USR_user_id) like lower( ? )) ULD, 
                               ZB_EKSG_XD REF WHERE (ULD.VALUE=REF.EKSG or ULD.value IS NULL))  
                GROUP BY value)  
                WHERE priv_display > 0 OR priv_insert > 0 OR priv_delete > 0 OR priv_update > 0  
                ORDER BY VALUE
      """

  private val userInfo = """
    select b.first_name || ' ' || b.name as value from c20_users a, c20_personnel b
    where a.psl_personal_id = b.personal_id and a.user_id = ?
    """
  def getUserName(userid: String): String = {
    val queryRes = executeQuery(userInfo, List(userid)).get.toString()
    queryRes
  }

  def isDBColumnExists(tableName: String, columnName: String): Boolean = {
    val dbRes = executeQuery(qryDbColumnExists, List("ZB_EKSG_XD", "KZ_AKTIV"))
    if (dbRes != None) true else false
  }

  /* Glue specific/related methods start */
  def defaultMapping = (rs: ResultSet) => SessionEntity(_value = Some(rs.getString("VALUE")))
  def load(id: Int) = loadAll.head
  def loadAll() = _load("", Nil)
  def save(entity: SessionEntity) = _save("", List(entity.value))
  def update(entity: SessionEntity) = {}
  /* Glue related methods end */

  /**
   * Executs the given queries by taking the given parameters,
   * and prepare the hash map which is required for RootSession.
   */
  def executeQuery(query: String, param: List[Any]): Option[Any] = {
    var dbResValue: Option[Any] = None

    try {
      val dbRes = _load(query, param)
      if (dbRes.size > 0) dbResValue = dbRes.head.value
    } catch {
      case e: SQLException => log.error("Database Error:, Unable to get the value for a query:" + query , e)
      case e: Throwable => {
        log.error("Unable to fetch the required value for a query:" + query , e)
      }
    } finally {
      /* Do finally operations here, if required*/
    } //end of try

    dbResValue
  } //end of prepareSession 

  /**
   * To get the logged in user entity by giving the user ID.
   */
  def getLoggedInUser(userIDParam: String): List[UserEntity] = {
    log.debug("Requested user entity ID:" + userIDParam)
    val loggedInUser: ListBuffer[UserEntity] = new ListBuffer()
    if (userIDParam == null || userIDParam.trim().equals("")) return loggedInUser.toList
    val con = RootApp.datasource.getConnection()
    try {
      val pstmt = con.prepareStatement(userRolesQuery)
      pstmt.setString(1, userIDParam.toUpperCase())
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        var applID = rs.getString("application_id")
        var funcID = rs.getInt("function_id")
        var role = rs.getString("name")
        var userID = rs.getString("user_id")
        loggedInUser.append(new UserEntity(userID, role, applID, funcID))
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Database error, Unable to get loggedin user entity for an a given userID:[" + userIDParam + "]" , sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Unable to get loggedin user entity for an a given userID:[" + userIDParam + "]" , e)
        throw e
      }
    } finally {
      log.debug("For a given user:[" + userIDParam + "]" + " enity is:" + loggedInUser)
      if (con != null) con.close()
    } //end of try

    loggedInUser.toList
  } //end of getLoggedInUser

  //this method is used to load all PUAR's from ZB_EKSG_XD
 val getAllPuars: List[EksgVo] = getAllPuarsFrmDB
  
  def getAllPuarsFrmDB(): List[EksgVo] = {
    val allPuars: ListBuffer[EksgVo] = new ListBuffer()
    val con = RootApp.datasource.getConnection()
    try {
      var pstmt = con.prepareStatement(puarQuery)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        var puar = rs.getInt("VALUE")
        allPuars.append(EksgVo(puar))
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Database error, Unable to get Puars:" , sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Unable to get Puars:" + e)
        throw e
      }
    } finally {
      log.debug("Puars :" + allPuars)
      if (con != null) con.close()
    } //end of try
    allPuars.toList
  }
 
 
 def getAllWhiteListPuarsFrmDB(): List[String] = {
    val allWhiteListPuars: ListBuffer[String] = new ListBuffer()
    val con = RootApp.datasource.getConnection()
    try {
      var pstmt = con.prepareStatement(whiteListPuarQuery)
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        var puar = rs.getInt("VALUE")
        allWhiteListPuars.append(puar.toString())
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Database error, Unable to get Puars:" , sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Unable to get Puars:" + e)
        throw e
      }
    } finally {
      log.debug("Puars :" + allWhiteListPuars)
      if (con != null) con.close()
    } //end of try
    allWhiteListPuars.toList
  }

  //this method is used to give the User Allowed PUAR's  
  def getUserPuars(userid: String, userRoles: List[UserEntity]): List[EksgVo] = {
    var userPuars: List[EksgVo] = getPreferredPuars(userid)
    if (isAdminOrSCRole(userRoles)) {
      userPuars = getAllPuars
    }
    userPuars
  }

  //this method is used to return the preferred PUAR's of user 
  def getPreferredPuars(userid: String): List[EksgVo] = {
    log.debug("Requested user entity ID:" + userid)
    val preferredPuars: ListBuffer[EksgVo] = new ListBuffer()
    if (userid == null || userid.trim().equals("")) return preferredPuars.toList
    val con = RootApp.datasource.getConnection()
    try {
      var pstmt = con.prepareStatement(preferredPuarQuery)
      pstmt.setString(1, userid.toUpperCase())
      var rs = pstmt.executeQuery()
      while (rs.next()) {
        var puar = rs.getInt("VALUE")
        preferredPuars.append(EksgVo(puar))
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Database error, Unable to get loggedin user entity for an a given userID:[" + userid + "]" , sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Unable to get loggedin user entity for an a given userID:[" + userid + "]" , e)
        throw e
      }
    } finally {
      log.debug("For a given user:[" + userid + "]" + " enity is:" + preferredPuars)
      if (con != null) con.close()
    } //end of try
    preferredPuars.toList
  }

  /*
    * This method is used to construct the assortment list for the logged in user
    * with the combination of PUAR and it also checks for the rights for the user
    * on PUAR defined in table C20_USR_Level_Data
    */
  def getUserAssortmentments(userId: String, userRoles: List[UserEntity]): List[AssortmentEntity] = {
    var asstEnty = ListBuffer[AssortmentEntity]()
    val con = RootApp.datasource.getConnection()
    try {
      var queryToExecute = userAllowedAssortmentQry
      //if the User has 4-ADMIN role or 7-SC role  
      val isAdmOrSC = isAdminOrSCRole(userRoles)
      if (isAdmOrSC) queryToExecute = assortmentAdminQuery
      val pstmt = con.prepareStatement(queryToExecute)
      if (!isAdmOrSC) pstmt.setString(1, userId)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        val prjID = rs.getInt("PROJEKT_XD_ID")
        val asstName = rs.getString("ASSORT_NAME")
        val puar = rs.getInt("PUAR")
        val asstType = rs.getInt("ASSORT_TYPE")
        val accessRight = rs.getInt("ACCESS_RIGHT")
        val status = rs.getString("STATUS")
        val validFrom = DateUtil.dbDateFormat.parse(rs.getDate("VALID_FROM").toString())
        val validTill = DateUtil.dbDateFormat.parse(rs.getString("VALID_UNTIL").toString())
        val isSplitAllowed=rs.getBoolean("IS_SPLIT_ALLOWED") 
        val isAutoExpAllowed = (if(rs.getString("IS_AUTO_EXP_ALLOWED")=="1") true else false)
        val pushThrough = (if(rs.getString("PUSH_THROUGH")=="1") true else false)        
        val enty = AssortmentEntity(prjID, asstName, puar, asstType, accessRight,validFrom,validTill)
        enty.status_=(status)
        enty.isAutoExpAllowed_=(isAutoExpAllowed)
        enty.pushThrough =pushThrough
        enty.isSplitAllowed=isSplitAllowed
        asstEnty.append(enty)
      } //end of while
      if (rs != null) rs.close()
     asstEnty = getValidDSDAsstsForSA(asstEnty)
    } catch {
      case sqlE: SQLException => {
        log.error("Getting assortment failed for the parms[ user ID:" + userId + "]" , sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting assortment failed for the parms[ user ID:" + userId + "]" , e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try       
    asstEnty.toList
  } //end of getAssortmentEntity

  /**Get all Assortments irrespective of the status */
  def getUserAssortmentmentsWthAllStatus(userId: String, userRoles: List[UserEntity]): List[AssortmentEntity] = {
    var asstEnty = ListBuffer[AssortmentEntity]()
    val con = RootApp.datasource.getConnection()
    try {
      var queryToExecute = userAllowedAssortmentWthAllStatusQry
      //if the User has 4-ADMIN role or 7-SC role  
      val isAdmOrSC = isAdminOrSCRole(userRoles)
      if (isAdmOrSC) queryToExecute = assortmentWthAllStatusAdminQuery
      val pstmt = con.prepareStatement(queryToExecute)
      if (!isAdmOrSC) pstmt.setString(1, userId)
      val rs = pstmt.executeQuery()
      while (rs.next()) {
        val prjID = rs.getInt("PROJEKT_XD_ID")
        val asstName = rs.getString("ASSORT_NAME")
        val puar = rs.getInt("PUAR")
        val asstType = rs.getInt("ASSORT_TYPE")
        val accessRight = rs.getInt("ACCESS_RIGHT")
        val status = rs.getString("STATUS")
        val validFrom = DateUtil.dbDateFormat.parse(rs.getDate("VALIDFROM").toString())
        val validTill = DateUtil.dbDateFormat.parse(rs.getString("VALIDTill").toString())
        val isSplitAllowed = rs.getString("IS_SPLIT_ALLOWED").equals("1") match{
          case true => true
          case _ => false
        }
        
        val enty = AssortmentEntity(prjID, asstName, puar, asstType, accessRight,validFrom,validTill)
        enty.status_=(status)
        enty.isSplitAllowed=(isSplitAllowed)
        asstEnty.append(enty)
      } //end of while
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Getting assortment failed for the parms[ user ID:" + userId + "]" , sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Getting assortment failed for the parms[ user ID:" + userId + "]" , e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try       OOOOOOOOOOOOOOOOOOOO
    return asstEnty.toList
  } //end of getAssortmentEntity
  
  
  
   /*get valid DSD assortments for SA screen  */
  def getValidDSDAsstsForSA(userAssortments:ListBuffer[AssortmentEntity]): ListBuffer[AssortmentEntity] = {
    var assrts = new StringBuffer    
     userAssortments.filter(_.assortType == 4).map(_.projektID.toString).foreach(ele => {
        assrts.append(ele)
        assrts.append(",")
      })
      assrts = if(assrts.length()>0) assrts.deleteCharAt(assrts.length() - 1) else assrts
    
    var pstmt: PreparedStatement = null
    val con = RootApp.datasource.getConnection()
    var validDSDassrtsForSa =ListBuffer[String]()
    
    try {
     if(assrts.length()>0) {
      pstmt = con.prepareStatement("""select distinct PROJEKT_XD_ID from ZB_BESTELLUNG where BESTELL_DAT=trunc(sysdate) and BESTELL_TYP= 'BBSU'and PROJEKT_XD_ID in (""" + assrts.toString() + """)""")
      var rs = pstmt.executeQuery()
      while(rs.next()) {
       validDSDassrtsForSa.+=:(rs.getInt("PROJEKT_XD_ID").toString())
      }
      if (rs != null) rs.close()
     userAssortments.filter(_.assortType == 4).foreach(ele =>{ 
      if(validDSDassrtsForSa.contains(ele.projektID.toString())) ele.isvalidDSDAsstrt =true
      else ele.isvalidDSDAsstrt =false
     })
    }
    } catch {
      case sqlE: SQLException => {
        log.error(" getValidDSDAsstsForSA is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getValidDSDAsstsForSA is failed:", e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try
    userAssortments
  } //end of getValidDSDAsstsForSA 
  

  def isAdminOrSCRole(userRoles: List[UserEntity]) = {
    userRoles.filter(ur => ur.funcID == UserRole.ADMIN || ur.funcID == UserRole.SC).size > 0
  }

  /*
    * This method is used to construct the store  list for the logged in user
    */
  def getUserStores(userId: String, userRoles: List[UserEntity]): ListBuffer[String] = {
    val con = RootApp.datasource.getConnection()
    val sidLb = new ListBuffer[String]
    val tmpSIDLb = new ListBuffer[String]
    val storeMD = RootApp.proxyMD.getStoreInfoMap()
    try {
      //if the User has 6-STORE role or 9-STORE2 role  
      val isStore = isStoreRole(userRoles)

      if (userRoles.filter(ur => ur.funcID == UserRole.ADMIN || ur.funcID == UserRole.SC || ur.funcID == UserRole.CM || ur.funcID == UserRole.READ).size > 0) {
        if (!storeMD.isEmpty) {
          val tempSeq = storeMD.toSeq.sortBy(r => (r._2.stNr))
          tempSeq.foreach(ele => sidLb.append(ele._2.stNr.toString()))
        }
      } else if (isStore) {
        var queryToExecute = userAllowedStoreQry
        val pstmt = con.prepareStatement(queryToExecute)
        pstmt.setString(1, userId)
        val rs = pstmt.executeQuery()
        while (rs.next()) {
          val sid = rs.getString("value")
          tmpSIDLb.append(sid)
        } //end of while

        /*sorting the sstores */
        if (!tmpSIDLb.isEmpty) {
          val tempSort = tmpSIDLb.sortBy(r => r)
          tempSort.foreach(ele => sidLb.append(ele))
        } // end of if 

        if (rs != null) rs.close()
        if (pstmt != null) pstmt.close()
        }
    } catch {
      case sqlE: SQLException => {
        log.error("getUserStores failed for the parms[ user ID:" + userId + "]" , sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getUserStores failed for the parms[ user ID:" + userId + "]" , e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try       
    sidLb
  } //end of getUserStores

  /*
    * This method is used to construct the store  list for the logged in user
    */
  def getUserStoresInfo(userId: String, userRoles: List[UserEntity]): HashMap[Int, String] = {
    val con = RootApp.datasource.getConnection()
    var sidHm = HashMap[Int, String]()
    val storeMD = RootApp.proxyMD.getStoreInfoMap()
    try {
      //if the User has 6-STORE role or 9-STORE2 role  
      val isStore = isStoreRole(userRoles)
      if (isStore) {
        var queryToExecute = userAllowedStoreQry
        val pstmt = con.prepareStatement(queryToExecute)
        pstmt.setString(1, userId)
        val rs = pstmt.executeQuery()
        while (rs.next()) {
          val sid = rs.getInt("value")
          val sidName = rs.getString("name")
          sidHm += (sid -> sidName)
        } //end of while

        if (rs != null) rs.close()
        if (pstmt != null) pstmt.close()
      } else {
        if (!storeMD.isEmpty) {
          storeMD.foreach(ele => sidHm += (ele._2.stNr -> ele._2.stName))
          //storeMD.toSeq.sortBy(r => (r._2.stNr)).foreach(ele => sidHm += (ele._2.stNr.toString() -> ele._2.stName))
        }
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getUserStoresInfo failed for the parms[ user ID:" + userId + "]" , sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("getUserStoresInfo failed for the parms[ user ID:" + userId + "]" , e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try       
    sidHm
  } //end of getUserStores

  def isStoreRole(userRoles: List[UserEntity]) = {
    userRoles.filter(ur => ur.funcID == UserRole.STORE || ur.funcID == UserRole.STORE2).size > 0
  }

  /* Query to get the user roles */
  private val userRolesQuery = """
  	 select cf.aln_application_id application_id, 
       cf.function_id function_id,
       cf.name name,
       cuf.usr_user_id user_id
       from c20_functions cf, c20_user_functions cuf
       where cf.function_id = cuf.ftn_function_id
       and cf.aln_application_id = 'ZB'
       AND cuf.ftn_aln_application_id = 'ZB'
       AND upper(cuf.usr_user_id) = ? 
      """

  private val assortmentAdminQuery = """
      select zpx.projekt_xd_id PROJEKT_XD_ID, zpx.projekt_name ASSORT_NAME, ze.eksg PUAR, zpx.kz_sortiment_typ ASSORT_TYPE, 2 ACCESS_RIGHT,zpx.status STATUS, zpx.zeitr_von VALID_FROM, zpx.zeitr_bis VALID_UNTIL, zpx.is_auto_exp_allowed, zpx.is_split_allowed,zpx.PUSH_THROUGH
      from zb_projekte_xd zpx, zb_eksg_xd ze where zpx.eksg_xd_id=ze.eksg_xd_id and zpx.status <> 'CLO'
      ORDER BY ze.eksg, upper(zpx.projekt_name)
      """
  private val filterProj = " AND zpx.projekt_xd_id=?"
  private val filterssortTyp = " AND zpx.kz_sortiment_typ=?"

  /*
  The below is check constraint present on C20_USR_Level_Data  
  priv_update  IN (-1,0,1) 
  AND priv_insert  IN (-1,0,1) 
  AND priv_delete  IN (-1,0,1) 
  AND priv_display IN (-1,0,1) 
  AND (value IS NOT NULL OR SIGN(priv_update + priv_insert + priv_delete + priv_display) = 1) 
  AND (priv_update <> 0 OR priv_insert <> 0 OR priv_delete <> 0 OR priv_display <> 0) 
  AND ((priv_update <= 0 AND priv_insert <= 0 AND priv_delete <= 0 AND priv_display <= 0) 
  OR   (priv_update >= 0 AND priv_insert >= 0 AND priv_delete >= 0 AND priv_display >= 0))      
 */

  private val userAllowedAssortmentQry = """
     SELECT zpx.projekt_xd_id PROJEKT_XD_ID, zpx.projekt_name ASSORT_NAME, ze.eksg PUAR, zpx.kz_sortiment_typ ASSORT_TYPE,
    		zpx.zeitr_von VALID_FROM ,zpx.zeitr_bis VALID_UNTIL,zpx.is_auto_exp_allowed,zpx.PUSH_THROUGH,zpx.is_split_allowed,
         max(  CASE
              WHEN cld.value IS NULL or(cld.priv_insert > 0 
                  or cld.priv_update > 0
                  or cld.priv_delete > 0)
              THEN 2
              ELSE 
                CASE
                 WHEN cld.priv_display > 0 AND (cld.priv_insert < 1 
                  AND cld.priv_update < 1
                  AND cld.priv_delete < 1)  THEN 1
                 ELSE 0
                END
          END ) ACCESS_RIGHT,zpx.status STATUS
      FROM C20_USR_Level_Data cld , c20_level_sources cls,
      zb_projekte_xd zpx, zb_eksg_xd ze
     WHERE lower(cls.name)            = lower('EKSG')  
       AND cls.aln_application_id     = 'NA'   -- Unterscheidung je nach Umgebung: bei CB 'MA', bei MD 'NA'
       AND cld.LSE_ALN_application_id = 'NA'   -- Unterscheidung je nach Umgebung: bei CB 'MA', bei MD 'NA'
       AND cld.LSE_level_nr           = cls.level_nr  
       AND zpx.eksg_xd_id=ze.eksg_xd_id and zpx.status <> 'CLO'
       AND (ze.eksg = value or value is null)
       AND cld.usr_user_id like ? 
       GROUP BY zpx.projekt_xd_id, zpx.projekt_name, ze.eksg, zpx.kz_sortiment_typ,zpx.zeitr_bis ,zpx.zeitr_von,zpx.status, zpx.is_auto_exp_allowed,zpx.PUSH_THROUGH,zpx.is_split_allowed
    ORDER BY ze.eksg, upper(zpx.projekt_name)
"""
 
   
   /*
    * This method is used to construct the store  list for the logged in user
    */
  def getUserPreferences(userId: String) = {
    val con = RootApp.datasource.getConnection()
    var colSelEntity:UserPrefColSelEntity = null
    var savedFilterEntity:UserPrefFilterEntity = null
    var rowSelEntity:UserPrefRowSelEntity=null
    try {
     
        var userColSelInfo = ""
        var userSavedFilterInfo = ""
        var userRowSelInfo = ""
        val pstmt = con.prepareStatement("select user_id, user_data,user_data_filter,USER_DATA_ROWS from zb_user_preferences where user_id = ?")
        pstmt.setString(1, userId)
        val rs = pstmt.executeQuery()
        while (rs.next) {
           userColSelInfo = rs.getString(2)
           userSavedFilterInfo = rs.getString(3)
           userRowSelInfo=rs.getString(4)
        }
        try{
           val gson=new Gson
           if (userColSelInfo != null && userColSelInfo.size > 1) colSelEntity=gson.fromJson(userColSelInfo, classOf[UserPrefColSelEntity])
           if (userRowSelInfo != null && userRowSelInfo.size > 1) rowSelEntity=gson.fromJson(userRowSelInfo, classOf[UserPrefRowSelEntity])
           if (userSavedFilterInfo != null && userSavedFilterInfo.size > 1) savedFilterEntity=gson.fromJson(userSavedFilterInfo, classOf[UserPrefFilterEntity])
          
        } catch {
      case e: Throwable => {
        log.error("getUserPreferences failed for the parms[ user ID:" + userId + "]" , e)
      }
        }
    
          
        if (rs != null) rs.close()
        if (pstmt != null) pstmt.close()
    } catch {
      case sqlE: SQLException => {
        log.error("getUserPreferences failed for the parms[ user ID:" + userId + "]" , sqlE)
        
      }
      case e: Throwable => {
        log.error("getUserPreferences failed for the parms[ user ID:" + userId + "]" , e)
        
      }
    } finally {
      if (con != null) con.close()
    } //end of try       
    (colSelEntity,savedFilterEntity,rowSelEntity)
  } //end of getUserPreferences
  
 // to set columns,filterpreferences for the respective logged in user
  def setUserPreferencesInDB(userId: String, userPref: String, isFromSavedFil:Boolean = false) = {
    val con = RootApp.datasource.getConnection()
    var isUserExist = false
    var result = 0
    try {

      var pstmt = con.prepareStatement("select user_id  from zb_user_preferences where user_id = ?")
      pstmt.setString(1, userId)
      val rs = pstmt.executeQuery()
      if (rs.next) isUserExist = true
      if (isUserExist) {
        val updQry = if(isFromSavedFil)savedFilterUpdQry else colSelUpdQry
        pstmt = con.prepareStatement(updQry)
        pstmt.setString(1, userPref)
        pstmt.setString(2, userId)
        result = pstmt.executeUpdate()
      } else {
        val insQry = if(isFromSavedFil)savedFilterInsQry else colSelInsQry
        pstmt = con.prepareStatement(insQry)
        pstmt.setString(1, userId)
        pstmt.setString(2, userPref)
        result = pstmt.executeUpdate()
      }
      if(!con.getAutoCommit()) con.commit()
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } catch {
      case sqlE: SQLException => {
        log.error("setUserPreferencesInDB failed for the parms[ user ID:" + userId + "]", sqlE)

      }
      case e: Throwable => {
        log.error("setUserPreferencesInDB failed for the parms[ user ID:" + userId + "]", e)

      }
    } finally {
      if (con != null) con.close()
    } //end of try       
    result
  } //end of setUserPreferencesInDB

  // to set rows for the respective logged in user
  def setUserPreferencesRowsOnDB(userId: String, userPref: String) = {
    val con = RootApp.datasource.getConnection()
    var isUserExist = false
    var result = 0
    try {

      var pstmt = con.prepareStatement("select user_id  from zb_user_preferences where user_id = ?")
      pstmt.setString(1, userId)
      val rs = pstmt.executeQuery()
      if (rs.next) isUserExist = true
      if (isUserExist) {
        pstmt = con.prepareStatement(updQryForRowSelect)
        pstmt.setString(1, userPref)
        pstmt.setString(2, userId)
        result = pstmt.executeUpdate()
      } else {
        pstmt = con.prepareStatement(insQryForRowSelect)
        pstmt.setString(1, userId)
        pstmt.setString(2, userPref)
        result = pstmt.executeUpdate()
      }
      if(!con.getAutoCommit()) con.commit()
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    } catch {
      case sqlE: SQLException => {
        log.error("setUserPreferencesRowsOnDB failed for the parms[ user ID:" + userId + "]", sqlE)

      }
      case e: Throwable => {
        log.error("setUserPreferencesRowsOnDB failed for the parms[ user ID:" + userId + "]", e)

      }
    } finally {
      if (con != null) con.close()
    } //end of try       
    result
  } //end of setUserPreferencesRowsOnDB

  //load the default userAccess
  def loadDefaultUserAccess(userId: String): java.util.HashMap[String, java.util.HashMap[String, java.util.List[String]]] = {
    val userAccessEntity = HashMap[String, HashMap[String, List[String]]]()
    val gson = new Gson
    var userAccess = new UserAccessSelEntity()
    val con = RootApp.datasource.getConnection()
    var isUserAccessExist = false
    var result = 0

    try {
      var pstmt = con.prepareStatement("select  USER_DATA_ROLES from zb_user_preferences where user_id = ?")
      pstmt.setString(1, userId)
      val rs = pstmt.executeQuery()
      if (rs.next) {
        isUserAccessExist = true
        if (rs.getString("USER_DATA_ROLES") != null && !rs.getString("USER_DATA_ROLES").equals("")) {
          val jsonObj = rs.getString("USER_DATA_ROLES")
          val userAccessEntity = gson.fromJson(jsonObj, classOf[UserAccessSelEntity])
          userAccess = userAccessEntity
        } else {
          val dbEntities = UserRoleAccessUtil.getDefaultDBValue()
          userAccess.userAccessSelMap_=(dbEntities)
          val gsonObj = gson.toJson(userAccess)
          val insQry = userAccessUpdQry
          pstmt = con.prepareStatement(insQry)
          pstmt.setString(1, gsonObj)
          pstmt.setString(2, userId)
          result = pstmt.executeUpdate()
        }
      }
      if (!isUserAccessExist) {
        val dbEntities = UserRoleAccessUtil.getDefaultDBValue()
        userAccess.userAccessSelMap_=(dbEntities)
        val gsonObj = gson.toJson(userAccess)
        val insQry = userRolesInsQry
        pstmt = con.prepareStatement(insQry)
        pstmt.setString(1, userId)
        pstmt.setString(2, gsonObj)
        result = pstmt.executeUpdate()
      }
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()

    } catch {
      case sqlE: SQLException => {
        log.error("loadDefaultUserAccess failed for the parms[ user ID:" + userId + "]", sqlE)

      }
      case e: Throwable => {
        log.error("loadDefaultUserAccess failed for the parms[ user ID:" + userId + "]", e)

      }

    } finally {
      if (con != null) con.close()
    }
    userAccess.getUserAccessSelMap()
  }

  //set user Prefered user Roles in DB
  def setUserAccessPreferencesInDB(userId: String = "UFMADMIN", userRoles: String) = {
    val con = RootApp.datasource.getConnection()
    var isUserExist = false
    var result = 0
    val rs: ResultSet = null
    var pstmt: PreparedStatement = null
    try {
      pstmt = con.prepareStatement(userAccessUpdQry)
      pstmt.setString(1, userRoles)
      pstmt.setString(2, userId)
      result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("setUserAccessPreferencesInDB failed for the parms[ user ID:" + userId + "]", sqlE)

      }
      case e: Throwable => {
        log.error("setUserAccessPreferencesInDB failed for the parms[ user ID:" + userId + "]", e)

      }
    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if (con != null) con.close()
    } //end of try       
    result

  }
  
  private val userAllowedStoreQry = """    
					SELECT to_char(value) value ,name  FROM 
						(SELECT VALUE,
                           name,
						   DECODE(MIN(priv_update),-1,0, MAX(priv_update)) PRIV_UPDATE, 
						   DECODE(MIN(priv_insert),-1,0, MAX(priv_insert)) PRIV_INSERT, 
						   DECODE(MIN(priv_delete),-1,0, MAX(priv_delete)) PRIV_DELETE,  
						   DECODE(MIN(priv_display),-1,0, MAX(priv_display)) PRIV_DISPLAY 
						   FROM 
						       (SELECT /*+ ORDERED INDEX (REF) */  
						       REF.bkz VALUE,
                   			   REF.bname name, 
						       ULD.priv_update,    
						       ULD.priv_insert,   
						       ULD.priv_delete,       
						       ULD.priv_display       
						       FROM
						           (
						           SELECT value,    
						           a.priv_update,    
						           a.priv_insert,   
						           a.priv_delete,   
						           a.priv_display   
						           FROM C20_USR_Level_Data a , c20_level_sources b  
						           WHERE lower(b.name)            = lower('BKZ')         
						           AND b.aln_application_id     = 'ZB'             
						           AND a.LSE_ALN_application_id = 'ZB'
						           AND a.LSE_level_nr           = b.level_nr     
						           AND lower(USR_user_id) like lower(?)
						           
						           ) ULD,        
						            zb_rt_bkz2_view REF 
						            WHERE (uld.VALUE = REF.bkz OR uld.VALUE IS NULL)  
						            AND TRUNC(SYSDATE) BETWEEN REF.gueltig_ab AND REF.gueltig_bis    
						            AND  kz_bkz_art = 0 
						            AND  kz_wws != 899     
						            AND  NVL(kz_schliessung, 0) = 0) 
						            GROUP BY value ,name )  WHERE 
						              priv_display > 0 
						              OR priv_insert > 0 
						              OR priv_delete > 0 
   """

  private val userAllowedAssortmentWthAllStatusQry = """
    SELECT zpx.projekt_xd_id PROJEKT_XD_ID, zpx.projekt_name ASSORT_NAME, ze.eksg PUAR, zpx.kz_sortiment_typ ASSORT_TYPE,  
         max(  CASE
              WHEN cld.value IS NULL or(cld.priv_insert > 0 
                  or cld.priv_update > 0
                  or cld.priv_delete > 0)
              THEN 2
              ELSE 
                CASE
                 WHEN cld.priv_display > 0 AND (cld.priv_insert < 1 
                  AND cld.priv_update < 1
                  AND cld.priv_delete < 1)  THEN 1
                 ELSE 0
                END
          END ) ACCESS_RIGHT,zpx.status STATUS, zpx.zeitr_von VALIDFROM, zpx.zeitr_bis VALIDTill , NVL(zpx.is_split_allowed,0) is_split_allowed 
      FROM C20_USR_Level_Data cld , c20_level_sources cls,
      zb_projekte_xd zpx, zb_eksg_xd ze
     WHERE lower(cls.name)            = lower('EKSG')  
       AND cls.aln_application_id     = 'NA'   -- Unterscheidung je nach Umgebung: bei CB 'MA', bei MD 'NA'
       AND cld.LSE_ALN_application_id = 'NA'   -- Unterscheidung je nach Umgebung: bei CB 'MA', bei MD 'NA'
       AND cld.LSE_level_nr           = cls.level_nr  
       AND zpx.eksg_xd_id=ze.eksg_xd_id 
       AND (ze.eksg = value or value is null)
       AND cld.usr_user_id like ? 
       GROUP BY zpx.projekt_xd_id, zpx.projekt_name, ze.eksg, zpx.kz_sortiment_typ,zpx.status,zpx.zeitr_von,zpx.zeitr_bis,zpx.is_split_allowed
    ORDER BY ze.eksg, upper(zpx.projekt_name)
  """
  private val assortmentWthAllStatusAdminQuery = """
      select zpx.projekt_xd_id PROJEKT_XD_ID, zpx.projekt_name ASSORT_NAME, ze.eksg PUAR, zpx.kz_sortiment_typ ASSORT_TYPE, 2 ACCESS_RIGHT,
    zpx.status STATUS, zpx.zeitr_von VALIDFROM, zpx.zeitr_bis VALIDTill , NVL(zpx.is_split_allowed,0) is_split_allowed 
      from zb_projekte_xd zpx, zb_eksg_xd ze where zpx.eksg_xd_id=ze.eksg_xd_id 
      ORDER BY ze.eksg, upper(zpx.projekt_name)
      """
 val colSelUpdQry = """update zb_user_preferences set user_data = ?, letz_aend_dat = sysdate where user_id = ? """
 val savedFilterUpdQry = """update zb_user_preferences set user_data_filter = ?, letz_aend_dat = sysdate where user_id = ? """
 val colSelInsQry = """insert into zb_user_preferences(user_id,user_data, letz_aend_dat,erst_aend_dat) values(?,?, sysdate,sysdate)"""
 val savedFilterInsQry = """insert into zb_user_preferences(user_id,user_data_filter, letz_aend_dat,erst_aend_dat) values(?,?, sysdate,sysdate)"""
 val userAccessUpdQry=""" update zb_user_preferences set USER_DATA_ROLES = ?, letz_aend_dat = sysdate where user_id = ?"""
 val userRolesInsQry = """insert into zb_user_preferences(user_id,USER_DATA_ROLES, letz_aend_dat,erst_aend_dat) values(?,?, sysdate,sysdate)"""
 val updQryForRowSelect = """update zb_user_preferences set user_data_rows = ?, letz_aend_dat = sysdate where user_id = ? """
 val insQryForRowSelect = """insert into zb_user_preferences(user_id,user_data_rows, letz_aend_dat,erst_aend_dat) values(?,?, sysdate,sysdate)"""
}//end of RootSessionGlue



