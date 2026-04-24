package net.metrosystems.ufm.orderschema.osdefinition.entity

import java.sql.{Connection, ResultSet, SQLException}

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp

@serializable
class OsDetailsArticleGlue(userID: String) extends DBGlue[OsDetailsArticleEntity]  {

    log.debug("call OSArticleSearchGlue")
  
  def defaultMapping = (rs: ResultSet) => new OsDetailsArticleEntity(rs.getInt("art_nr")
				  													    ,rs.getString("art_bez")
				  														,rs.getString("sorten_text")
				  														,rs.getInt("var")
				  														,rs.getInt("gebi_nr"),
				  														rs.getDate("best_schema_xd_id"),
				  														rs.getDate("best_schema_artikel_xd_id"),
				  														false)
  
  def load(id: Int) = _load("", List(id)).head  
  def save() = {}
  def save(entitiy: OsDetailsArticleEntity) = {}
  def update(entity: OsDetailsArticleEntity) = {}

  def loadAll() = {
	  try {
		  _load("""select distinct av.art_nr, av.art_bez, av.sorten_text, av.var, av.gebi_nr
				from zb_artikel_view av
				where sysdate between av.maj_gueltig_ab and av.maj_gueltig_bis
				and sysdate between av.max_gueltig_ab and av.max_gueltig_bis
				and sysdate between av.mam_gueltig_ab and av.mam_gueltig_bis""", Nil)
	  }
	  catch {
		case sqlE: Exception => {
			log.error("Load all Articles failed (SQL):" ,sqlE)
			throw sqlE
		}
		case e: Exception => {
			log.error("Load all Articles failed:" ,e)
			throw e
		}	
	  }
  }//end of loadAll
  
  def loadFilter(puar: String, groupID: String) = {
	  try {
		  _load("""select av.art_nr, av.art_bez, av.sorten_text, av.var, av.gebi_nr, zbs.best_schema_xd_id, zba.best_schema_artikel_xd_id
				from zb_artikel_view av, zb_best_schema_artikel_xd zba, zb_best_schema_xd zbs
				where sysdate between av.maj_gueltig_ab and av.maj_gueltig_bis
				and sysdate between av.max_gueltig_ab and av.max_gueltig_bis
				and sysdate between av.mam_gueltig_ab and av.mam_gueltig_bis
				and av.eksg LIKE """ + puar + """
				and av.art_nr = zba.art_nr
				and av.gebi_nr = zba.gebi_nr
				and av.var = zba.var
				and zba.best_schema_xd_id = zbs.best_schema_xd_id
		        and zbs.best_schema_grp_xd_id LIKE """ + groupID + """
		        and sysdate+1 between zbs.gueltig_ab and zbs.gueltig_bis""", Nil)
	  }
	  catch {
		case sqlE: Exception => {
			log.error("Load all Articles failed (SQL):" ,sqlE)
			throw sqlE
		}
		case e: Exception => {
			log.error("Load all Articles failed:" ,e)
			throw e
		}	
	  }
  }//end of loadAll
  
  
      /* Query to add/insert the new PUAR */
  def getOSArticleInsertQuery(parent: OsDetailsArticleEntity): StringBuffer = {

    /* Note: The puar number must be exists in RT_C_EKSG table */
   
    var sbArticleInsertQuery: StringBuffer = new StringBuffer("""insert into zb_best_schema_artikel_xd (BEST_SCHEMA_ARTIKEL_XD_ID      
,ART_NR                         
,VAR                            
,GEBI_NR                        
,BEST_SCHEMA_XD_ID              
,ERST_PERS_NR                   
,ERST_DAT                       
,AEND_PERS_NR                   
,LETZ_AEND_DAT                  
,GUELTIG_AB                     
,GUELTIG_BIS) Values (""")
      .append("HAQ_SEQ01.nextval, ")
      .append(parent.art_no).append(" , ")
      .append(parent.varnr).append(" , ")
      .append(parent.gebi_nr).append(" , ")
      .append(parent.best_schema_xd_id).append(" , ")
      .append("'").append(userID).append("' , ")
      .append(" sysdate ").append(", ")
      .append("'").append(userID).append("' , ")
      .append(" sysdate ").append(", ")
      .append(" trunc(sysdate +1) ").append(", ")
      .append(" to_date('01.01.2949','dd.mm.yyyy') ").append(") ")

      log.debug(sbArticleInsertQuery.toString())
      
    sbArticleInsertQuery
  } //end of getGROUPInsertQuery   
  
    /**
   * INSERT new GROUP Record to DB
   */
  def insertOSArticle(parent: OsDetailsArticleEntity, con: Connection): Boolean = {
    var result = false
    var insertQuery: String = ""
    try {
      insertQuery = getOSArticleInsertQuery(parent).toString()
      val pstmt = con.prepareStatement(insertQuery)
      insertQuery

      pstmt.execute()
      
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Save Article is failed: Query:" + insertQuery ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Save Article is failed: Query:" + insertQuery ,e)
        throw e
      }
    } finally {
      log.error("Save Article:" + parent.art_no + "Var: " + parent.varnr + "Gebi: " + parent.gebi_nr + " status:" + result)
    } //end of try

    result
  } //end of insertMaintGroup --saveCuttOffTimes
  
    /**
   * **************************************************************
   * To delete the given GroupID in DB
   * @return true if operation is success, false otherwise
   */
  def deleteOSArticleID(best_schema_artikel_xd_id: Int, con: Connection): Boolean = {
    var result = false
    //val con = RootApp.datasource.getConnection()
    log.info(" Delete request for Article:" + best_schema_artikel_xd_id)
    try {
      
      
      val pstmt = con.prepareStatement("delete ZB_BEST_SCHEMA_ARTIKEL_XD where best_schema_artikel_xd_id = ?")

      pstmt.setInt(1, best_schema_artikel_xd_id)
      result = pstmt.execute()
      
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Delete Article ID is failed:" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Delete Article ID is failed:" ,e)
        throw e
      }
    } finally {
      log.info("Delete Article:" + best_schema_artikel_xd_id + " status:" + result)
    } //end of try

    result
  } //end of deletePurchaseArea
  
  def doSync(liArticle: ListBuffer[OsDetailsArticleEntity]): Boolean = {
    
    log.debug("OSDetailsArticleGlue - doSync")
    
    val allToBeAdded = liArticle filter(_.changeType == StateChangeType.ADD )
    val allToBeDeleted = liArticle filter(_.changeType == StateChangeType.DELETE )
    
    var isSuccess = false
    val con = RootApp.datasource.getConnection()
    try {
      
	     /* add new Group Information 
	     * in case of first created Master, Master ID will be selected 
	     */
	    for( gde <- allToBeAdded){
	      insertOSArticle(gde, con)
	          
	      isSuccess = true
	    }
    
		
	    for( gde <- allToBeDeleted){
	      deleteOSArticleID(gde.best_schema_artikel_xd_id, con)
	      isSuccess = true
	    } 
    
	    //if(!con.getAutoCommit()) con.commit()
	    isSuccess = true
    } catch {
      case e: Exception => {
        isSuccess = false
        log.error("Data sync operation of OSArticle is failed:" ,e)
       // con.rollback()
        throw e
      }
    } finally {
      //do finally operations
      if (con != null) con.close()
    } //end of try

    isSuccess}
  
}