package net.metrosystems.ufm.generalparameter.entity

import java.sql.{ResultSet, SQLException, Types}
import scala.annotation.serializable
import scala.collection.mutable.{HashMap, ListBuffer}
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import java.sql.PreparedStatement
import net.metrosystems.ufm.common.util.UFMUtils
import java.sql.Connection

@serializable
class SalesLineTabGlue extends DBGlue[SalesLineEntity] {
	def defaultMapping = (rs: ResultSet) => SalesLineEntity (rs.getInt("id"), rs.getInt("sl_id"), rs.getBoolean("isActive"),
																	   rs.getBoolean("isMGLSalesLine"), Option(rs.getInt("pseudoStore")), false)
	/**
	 * To load the existing SalesLines for GP.
	 */
	def loadSalesLineParams(): List[SalesLineEntity] = {
		val con = RootApp.datasource.getConnection()
		var slEntity = SalesLineEntity(-1, -1, false, false, None, false)
		var liResult: List[SalesLineEntity] = Nil				
		try {
			val stmnt = con.prepareStatement("SELECT RT_VL2.vl, (select distinct vl from rt_vl2 where hier_lfd = zb_vl.sub_in_hier_lfd) superVL,ZB_VL.* FROM ZB_VL, RT_VL2 WHERE ZB_VL.hier_lfd = RT_VL2.hier_lfd AND sysdate BETWEEN RT_VL2.gueltig_ab AND RT_VL2.gueltig_bis order by 1 ")
			val rs = stmnt.executeQuery()
			while (rs.next()) {			
				val id = rs.getInt("VL")         //refers to RT_VL2.VL
				val sl_id  = rs.getInt("VL_ID")  //refers to ZB_VL.VL_ID
				val isAct = rs.getInt("KZ_AKTIV")				
				val isMglSalLine = rs.getString("KZ_MGL")
        val superSLId = if(rs.getString("superVL") != null)rs.getInt("superVL") else 0
				var pseudoStHierNr = rs.getInt("HIER_LFD_SEND") //will be used to fetch pseudo store.							
				log.debug("id:->" + id + "<- sl_Id:->" + sl_id + "<-  isAct:->" + isAct + "<-" + isMglSalLine + ":" + pseudoStHierNr)
				
				var isActive = false
				if(isAct == 1) isActive = true				
				var isMGLSL = false
				if(isMglSalLine != null && isMglSalLine.trim().equals("1")) isMGLSL = true					
				//if(pseudoStHierNr == null) pseudoStHierNr = -1								
				var slEnty = SalesLineEntity(id, sl_id, isActive, isMGLSL, None, false, pseudoStHierNr,0,superSLId)	
				liResult ::= slEnty
			}//end of while
			if (rs != null) rs.close() 
						
			val pseudoStmnt = con.prepareStatement("SELECT zb_rt_bkz2_view.bkz FROM zb_rt_bkz2_view WHERE zb_rt_bkz2_view.kz_bkz_art = 2  AND zb_rt_bkz2_view.kz_wws = 899 AND NVL (zb_rt_bkz2_view.kz_schliessung, 0) = 0 AND TRUNC(SYSDATE) BETWEEN zb_rt_bkz2_view.gueltig_ab AND zb_rt_bkz2_view.gueltig_bis AND zb_rt_bkz2_view.vl = ? AND zb_rt_bkz2_view.hier_lfd = ? ")

			for (ele <- liResult) {								
				if(ele.pseudoStHierNr != -1) {									
          var ispseudoStoreExist = false
					pseudoStmnt.setInt(1, ele.id)
					pseudoStmnt.setInt(2, ele.pseudoStHierNr)									
					val rsChailds = pseudoStmnt.executeQuery()
					while (rsChailds.next()) {
						//if(rsChailds.getInt("BKZ") != null) ele.pseudoStore = Option(rsChailds.getInt("BKZ"))
						ele.pseudoStore = Option(rsChailds.getInt("BKZ"))
            ispseudoStoreExist = true
					}										
          if (!ispseudoStoreExist) {
            pseudoStmnt.setInt(1, RootApp.vl)
            val rsChailds = pseudoStmnt.executeQuery()
            while (rsChailds.next()) {
              //if(rsChailds.getInt("BKZ") != null) ele.pseudoStore = Option(rsChailds.getInt("BKZ"))
              ele.pseudoStore = Option(rsChailds.getInt("BKZ"))
            }
          }
					if (rsChailds != null) rsChailds.close() 
				}//end of PseudoStHierNr check								
			}//end of for.

		} catch {
			case sqlE:SQLException => { 
				log.error("Load saleslines faild:" ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("Load saleslines faild:" ,e) 
				throw e
			}
		} finally {
			if (con != null) con.close()
		}//end of try
		
		liResult				
	}//end of loadOrderReportsParam
		
	/**
	 * To fetch the PseudoStore hierarchy number for a given sales line and pseudo store.
	 * If nothing is found it will return null.
	 */
	def findAvailablePseudoSTHierarchyNumber(sl: Integer, pseudoST: Option[Any]): Option[Int]  = {
		val con = RootApp.datasource.getConnection()
		var pseudoSTHrchyNo: Option[Int] = None
		
		val query: String = "SELECT store.hier_lfd FROM zb_rt_bkz2_view store WHERE store.kz_bkz_art = 2 AND store.kz_wws = 899  AND NVL (store.kz_schliessung, 0) = 0 AND TRUNC(SYSDATE) BETWEEN store.gueltig_ab AND store.gueltig_bis  AND store.vl = ?  AND store.bkz = ? "
		try {
			val stmntHrcy = con.prepareStatement(query)
			stmntHrcy.setInt(1, sl)
			stmntHrcy.setInt(2, pseudoST.get.asInstanceOf[Int])			
			val rs = stmntHrcy.executeQuery()
			while(rs.next()) {
				pseudoSTHrchyNo = Some(rs.getInt("HIER_LFD"))
				pseudoSTHrchyNo
			}			 			
		} catch {
			case sqlE:SQLException => {  
				log.error("For Params:[" + sl + ", " + pseudoST + "] Query:" +  query)
				log.error("Finding of available pseudo store hierarchy number failed:" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
				log.error("For Params:[" + sl + ", " + pseudoST + "] Query:" +  query)
				log.error("Finding of available pseudo store hierarchy number failed:" ,e)
				throw e
			}
		} finally {
			log.info("For a given salesline, pseudoST:" + sl + "," + pseudoST + " Pseudo store hierarchy number:" + pseudoSTHrchyNo)
			if (con != null) con.close()
		}//end of try
		
		pseudoSTHrchyNo
	}//end of findAvailablePseudoSTHierarchyNumber
	
	/**
	 * To save the list of SalesLineEntites to DB.
	 */
	def save(slList:ListBuffer[SalesLineEntity]):Boolean = {		
		var isSaved = false	
		val con = RootApp.datasource.getConnection()
		try {			
			var updateStmt = "update ZB_VL set kz_aktiv = ? , kz_mgl = ? , hier_lfd_send = ? where VL_ID = ? "
			val pstmt  = con.prepareStatement(updateStmt)
			var noOfUpdatedRec = 0
			
			var noOfRecUpd = 0
			for(slEntity <- slList) {
				pstmt.setInt(1, if (slEntity.isActive) 1 else 0)
				pstmt.setString(2, if (slEntity.isMGLSalesLine) "1" else "0")
				
				if(slEntity.pseudoStHierNr != null && 
						   slEntity.pseudoStHierNr != -1 && slEntity.pseudoStHierNr != 0) {
					pstmt.setInt(3, slEntity.pseudoStHierNr)
				} else {
					pstmt.setNull(3, Types.NULL)
				}
				pstmt.setInt(4, slEntity.sl_id)							
				noOfRecUpd = pstmt.executeUpdate()
				log.debug("Number of records are updated:" + noOfRecUpd + " for SL:" + slEntity)
			}//end of for.			
			
			isSaved = true
		} catch {
			case sqlE:SQLException => {
				log.error("Save saleslines failed:" ,sqlE)
				throw sqlE
			}
			case e: Throwable => {
				log.error("Save saleslines failed:" ,e)
				throw e
			}
		} finally {
			log.info("Save salesline to DBstatus:" + isSaved)
			if (con != null) con.close()
		}//end of try
		
		isSaved
	}//end of save
		
	/**
	 * To save the given SteeringParam to the DB
	 */
	def save(entity: SalesLineEntity) = {	}//end of save
	
	def loadAll() = loadSalesLineParams
	def save() = {}
	def load(id: Int) = loadSalesLineParams.head
	def update(entity: SalesLineEntity) = {}
	
	
	/**
	 * To fetch list of stores of a sales line by giving its hierarchy number.
	 * Note:- Will be used in PUAR tab panel
	 */
	def getActiveSLs():HashMap[Int, Int] = {
		var hmActSLs = new HashMap[Int, Int]()
		val con = RootApp.datasource.getConnection()
		try {
			val stmnt = con.prepareStatement(qryForActiveSLs)
			val rs = stmnt.executeQuery()
			while (rs.next()) {							
				var sl     = rs.getInt("VL")
				var hierNo = rs.getInt("HIER_LFD") 
				hmActSLs += sl -> hierNo
			}//end of while
			
			if (rs != null) rs.close() 
		} catch {
			case sqlE:SQLException => { 
				log.error("Load all active SLs failed(" + hmActSLs + ")" ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("Load all active SLs failed(" + hmActSLs + ")" ,e) 
				throw e
			}
		} finally {
			if (con != null) con.close()
		}//end of try
		
		return hmActSLs
	}//end of getAllStores
	
	/**
	 * To fetch list of stores of a sales line by giving its hierarchy number.
	 * Note:- Will be used in PUAR tab panel
	 */
	def getAllStores(hierNo: Integer):ListBuffer[Int] = {
		var liStore = new ListBuffer[Int]()
		val con = RootApp.datasource.getConnection()
		try {
			val stmnt = con.prepareStatement(qryForStoreLi)
			stmnt.setInt(1, hierNo)
			val rs = stmnt.executeQuery()
			while (rs.next()) {							
				liStore.append(rs.getInt("bkz"))
			}//end of while
			
			if (rs != null) rs.close() 
		} catch {
			case sqlE:SQLException => { 
				log.error("Load all stores for a given SL hierarchy number:(" + hierNo + ")" ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("Load all stores for a given SL hierarchy number:(" + hierNo + ")" ,e) 
				throw e
			}
		} finally {
			if (con != null) con.close()
		}//end of try
		
		return liStore
	}//end of getAllStores
	
	/**
   * To get the sales line id by giving sales line number.
   */
  def getNoOfSLDependentOS(sl_id: Integer): Int = {  	
  	var isSaved = false
  	var result:Int = -1  
		val con = RootApp.datasource.getConnection()
		try {						
			val pstmt  = con.prepareStatement(queryToFetchSLDependentOS)
			pstmt.setInt(1, sl_id)

			val rs = pstmt.executeQuery()
			while (rs.next()) {
				result = rs.getInt("my_count")
			}//end of while			
			if(rs != null) rs.close()			
		} catch {			
			case sqlE:SQLException => { 
				log.error("Getting the count of dependent order schemas for a giviven sl_id is failed:"+ queryToFetchSLDependentOS ,sqlE) 
				throw sqlE
			}
			case e: Throwable => {
				log.error("Getting the count of dependent order schemas for a giviven sl_id is failed:"+ queryToFetchSLDependentOS ,e) 
				throw e
			}			
		} finally {
			log.info("For salesline Id:"+ sl_id + " count of dependent order schemas is" + result)
			if (con != null) con.close()
		}//end of try
		
		result
  }//end of SLID
	
  
  /**To Get Preferred Sales Lines to add as Sub Sales Line for UFM */
  def getPrefferedSLsToAdd()={
    val con = RootApp.datasource.getConnection()
    var liResult  = List[SalesLineEntity]() 
    var stmnt:PreparedStatement = null
    var rs:ResultSet = null
    
    try {
      stmnt = con.prepareStatement(getPreferredSubSLQry)
      rs = stmnt.executeQuery()
      while (rs.next()) {     
        var slEnty = SalesLineEntity(rs.getInt("vl"), 0, false, false, None, false, -1,rs.getInt("hier_lfd"))
        slEnty.slName_=(rs.getString("vl_bez"))
        liResult ::= slEnty
      }//end of while
      if (rs != null) rs.close() 
    } catch {
      case sqlE:SQLException => { 
        log.error("Load sub sales Lines faild:" ,sqlE) 
        throw sqlE
      }
      case e: Throwable => {
        log.error("Load sub sales line faild:" ,e) 
        throw e
      }
    } finally {
      if(stmnt != null) stmnt.close
      if(rs != null) rs.close
      if (con != null) con.close()
    }//end of try
    liResult        
  }
  
   /** Operation to Prepare Order Price Details Information for the Supplier  */

  def addSubSL(slEntity: SalesLineEntity, loggedInUserId: String, mainSLPsuedoHierNr:Int): Int = {
    var result = 0
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    try {
      val sl_id = getMaxSLID(con)+1
        pstmt = con.prepareStatement(addSubSLQry)
        log.debug("inserting sub sales line details :" + addSubSLQry)
        pstmt.setInt(1, sl_id)
        pstmt.setInt(2, 1) //kz_aktiv = 1 for Sub sales line
        pstmt.setInt(3, 0) //kz_mgl = 0 for Sub sales line
        pstmt.setInt(4, slEntity.slHierNr)
        pstmt.setString(5, UFMUtils.trim(loggedInUserId, 12))
        pstmt.setString(6, UFMUtils.trim(loggedInUserId, 12))
        if(mainSLPsuedoHierNr != 0 && mainSLPsuedoHierNr != -1)pstmt.setInt(7, mainSLPsuedoHierNr) else  pstmt.setNull(7, java.sql.Types.INTEGER)
        pstmt.setInt(8, RootApp.vl_HierLfd)
        result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("addSubSL operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("addSubSL operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if(con != null) con.close
    } //end of finally
    result
  } //end of addSubSL
  
  /** Operation to to Delete the Sub Sales Line  */

  def deleteSubSL(slEntity: SalesLineEntity): Int = {
    var result = 0
    val con = RootApp.datasource.getConnection()
    var pstmt: PreparedStatement = null
    try {
      val sl_id = 0
        pstmt = con.prepareStatement("delete zb_vl where vl_id = ?")
        log.debug("inserting sub sales line details : delete zb_vl where vl_id = ?")
        pstmt.setInt(1, slEntity.sl_id)
        result = pstmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("deleteSubSL operation is failed for SA articles")
        result = -1
        throw sqlE
      }
      case e: Throwable => {
        log.error("deleteSubSL operation is failed for SA articles")
        result = -1
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if(con != null) con.close
    } //end of finally
    result
  } //end of deleteSubSL
  
	/**
   * To fetch max VL_ID from ZB_VL table.
   */
  def getMaxSLID(con:Connection):Int = {
    var id = 0
    try {
      val stmnt = con.prepareStatement("select max(vl_id) id from zb_vl")
      val rs = stmnt.executeQuery()
      while (rs.next()) {             
       id    = rs.getInt("id")
      }//end of while
      
      if (rs != null) rs.close() 
    } catch {
      case sqlE:SQLException => { 
        log.error("getting of Max sl id failed", sqlE) 
        throw sqlE
      }
      case e: Throwable => {
        log.error("getting of Max sl id failed", e) 
        throw e
      }
    } finally {
    }//end of try
    
    return id
  }//end of getMaxSLID


  /**
   * Query to get preferred sub SL
   */
  val getPreferredSubSLQry = """
    SELECT distinct RT_VL2.vl,rt_vl2.vl_bez, rt_vl2.hier_lfd FROM  RT_VL2 
      WHERE  RT_VL2.hier_lfd not in (select hier_lfd from ZB_VL)
        AND sysdate BETWEEN RT_VL2.gueltig_ab AND RT_VL2.gueltig_bis
        order by 1
    """
  
  val addSubSLQry = """
    Insert into zb_vl (vl_id,kz_aktiv,kz_mgl,hier_lfd, erst_pers_nr,erst_dat,aend_pers_nr,letz_aend_dat,hier_lfd_send,sub_in_hier_lfd) 
      values(?,?,?,?,?,sysdate,?,sysdate,?,?)
    """
	
	/**
	 * Query to fetch the active SLs - Currently It will always be only one sl	
	 */
	var qryForActiveSLs ="""
SELECT RT_VL2.vl, ZB_VL.* FROM ZB_VL, RT_VL2 
WHERE ZB_VL.hier_lfd = RT_VL2.hier_lfd 
AND ZB_VL.KZ_AKTIV = 1
AND ZB_VL.KZ_MGL = 0 
AND sysdate BETWEEN RT_VL2.gueltig_ab AND RT_VL2.gueltig_bis 
"""
	
	/**
	 * Query to fetch list of stores of a sales line by giving its heirarchy number.
	 */
	var qryForStoreLi  ="""
SELECT DISTINCT
	    st.hier_lfd, st.bkz, st.bname, st.kz_liefersplit
	    FROM zb_rt_bkz2_view st, rt_vl2 sl
	    WHERE
	    st.vl = sl.vl
	    AND st.kz_wws != 899
	    AND sl.KZ_WWS != 899
	    AND NVL(st.kz_schliessung, 0) = 0 
	    AND NVL(st.kz_bkz_art, 0) = 0 
	    AND st.bkz != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE', 555)
	    AND sysdate BETWEEN st.gueltig_ab AND st.gueltig_bis
	    AND sysdate BETWEEN sl.gueltig_ab AND sl.gueltig_bis
	    AND sl.hier_lfd = ? 
	    ORDER BY st.bkz
"""
		
	var queryToFetchSLDependentOS =  """
select count(*) as my_count from ZB_BEST_SCHEMA_GRP_VL_XD where vl_id = ?
"""		
/********** case class for reference ********	 
	case class SalesLineEntity (
    var id: Integer     //refers to RT_VL2.VL
  	, var sl_id: Integer  //refers to ZB_VL.VL_ID
  	, var isActive: JBoolean  
  	, var isMGLSalesLine: JBoolean  
  	, var pseudoStore: Integer
  	, var canEdit: JBoolean 
  	, var pseudoStHierNr: Integer = -1) {}
	  
	  id  [RT_VL2.VL_ID - Number(3) - Not Null]
	  isActive [ZB_VL.KZ_AKTIV - NUMBER(1) - Not Null]
	  isMGLSalesLine [ZB_VL.KZ_MGL - Varchar2(240) - Not Null] 
	  pseudoStore [zb_rt_bkz2_view.BKZ - NUMBER(5) - Not Null]
	  
-- To get all sales lines
SELECT RT_VL2.vl, ZB_VL.* FROM ZB_VL, RT_VL2 
WHERE ZB_VL.hier_lfd = RT_VL2.hier_lfd 
AND sysdate BETWEEN RT_VL2.gueltig_ab 
AND RT_VL2.gueltig_bis order by 1 

-- To find out pseudo store (bkz) for a given sl and heirarchy number
SELECT zb_rt_bkz2_view.bkz FROM zb_rt_bkz2_view WHERE zb_rt_bkz2_view.kz_bkz_art = 2 
AND zb_rt_bkz2_view.kz_wws = 899 
AND NVL (zb_rt_bkz2_view.kz_schliessung, 0) = 0 
AND TRUNC(SYSDATE) BETWEEN zb_rt_bkz2_view.gueltig_ab 
AND zb_rt_bkz2_view.gueltig_bis AND zb_rt_bkz2_view.vl = 11 
AND zb_rt_bkz2_view.hier_lfd = 8370   

--To find out Heirarchy number if we give sl and pseudo store
SELECT store.hier_lfd FROM zb_rt_bkz2_view store  
WHERE store.kz_bkz_art = 2  
AND store.kz_wws = 899  
AND NVL (store.kz_schliessung, 0) = 0 
AND TRUNC(SYSDATE) BETWEEN store.gueltig_ab 
AND store.gueltig_bis  
AND store.vl = 11  
AND store.bkz = 704 

--To update the SL info
update ZB_VL set kz_aktiv = ?, kz_mgl = ?, hier_lfd_send = ? where VL_ID = ?

--To fetch all the stores of a salesline by giving the heirchy number
SELECT DISTINCT
	    st.hier_lfd, st.bkz, st.bname, st.kz_liefersplit
	    FROM zb_rt_bkz2_view st, rt_vl2 sl
	    WHERE
	    st.vl = sl.vl
	    AND st.kz_wws != 899
	    AND sl.KZ_WWS != 899
	    AND NVL(st.kz_schliessung, 0) = 0 
	    AND NVL(st.kz_bkz_art, 0) = 0 
	    AND st.bkz != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE', 555)
	    AND sysdate BETWEEN st.gueltig_ab AND st.gueltig_bis
	    AND sysdate BETWEEN sl.gueltig_ab AND sl.gueltig_bis
	    AND sl.hier_lfd = ? 
	    ORDER BY st.bkz

	  
	********* case class for reference ********/
}//end of SteeringParamTabGlue

