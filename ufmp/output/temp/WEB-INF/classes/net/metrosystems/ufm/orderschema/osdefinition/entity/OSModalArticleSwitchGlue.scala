package net.metrosystems.ufm.orderschema.osdefinition.entity

import java.sql.ResultSet
import scala.annotation.serializable
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.persistence.RawORM
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.orderschema.entity.OSGlue
import net.metrosystems.ufm.orderschema.entity.OSGroupDefEntity
import net.metrosystems.base.util.DateUtil
import java.sql.Connection
import java.sql.CallableStatement
import java.util.Date
import java.sql.SQLException
import java.sql.PreparedStatement

class OSModalArticleSwitchGlue extends DBGlue[OSModalArticleSwitchEntity] {

  log.debug("call OSModalArticleSwitchGlue")
  
  


  def defaultMapping = (rs: ResultSet) => new OSModalArticleSwitchEntity(rs.getInt("case")
                                                                        ,rs.getInt("best_schema_xd_id") 
                                                                        ,rs.getInt("best_schema_xd_grp_id")
                                                                        ,rs.getString("best_schema_bez"))

  def load(id: Int) = _load("", List(id)).head
  def save() = {}
  def save(entitiy: OSModalArticleSwitchEntity) = {}
  def update(entity: OSModalArticleSwitchEntity) = {}

  def loadAll() = { _load("select best_schema_xd_id from zb_best_schema_xd", Nil) } //end of loadAll

  def validMapping = (rs: ResultSet) => new ArtNoEntity(rs.getInt("art_nr"))
  
  def validDateMapping = (rs: ResultSet) =>( rs.getDate("partPeriod") ) //new ValidPeriodEntity(rs.getDate("partPeriod"))
  
  def loadValid(artList: ListBuffer[OsDetailsArticleEntity]) = {

    var art_nr = 0
    var var_nr = 0
    var geb_nr = 0
  
    try {
      for (l <- artList){
        art_nr = l.art_no
        var_nr = l.varnr
        geb_nr = l.gebi_nr
      }
       val sql = """select distinct art_nr
	    		      from zb_projektartikel_xd
	    		     where art_nr = (?)
    		  		   and var = (?)
    		  		   and gebi_nr = (?)
                	   and trunc(sysdate) <= gueltig_bis"""

      new RawORM().load[ArtNoEntity](() => RootApp.datasource.getConnection(),
        sql,
        List(art_nr,var_nr,geb_nr),
        validMapping)
      
    } catch {
      case e: Exception => {
        log.error("loadValid failed: " ,e)
        throw e
      }
    }
  } 
  

  def getValidUntil(best_schema_xd_id: Int, art_nr: Int, varno: Int, gebi_nr: Int, con: Connection): java.sql.Date = {
    var result: java.sql.Date = DateUtil.toSqlDate(DateUtil.getCurrentDate())
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement("select b.gueltig_bis as partPeriod from  zb_best_schema_artikel_xd b where b.best_schema_xd_id = ? and b.art_nr = ? and b.var = ? and b.gebi_nr = ?")
      pStmt.setInt(1, best_schema_xd_id)
      pStmt.setInt(2, art_nr)
      pStmt.setInt(3, varno)
      pStmt.setInt(4, gebi_nr)
      val rs = pStmt.executeQuery()
      while (rs.next()) { result = DateUtil.toSqlDate(rs.getDate("partPeriod")) } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("Getting getValidUntil failed.")
        throw sqlE
      }
      case e:Throwable => {
        log.error("Getting getValidUntil failed")
        throw e
      }
    } finally {
      log.info("getValidUntil is" + result)
    } //end of try
    result
  } 
  

  def getValidFrom(best_schema_xd_id: Int, art_nr: Int, varno: Int, gebi_nr: Int, con: Connection): java.sql.Date = {
    var result: java.sql.Date = DateUtil.toSqlDate(DateUtil.getCurrentDate())
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement("select b.gueltig_ab as partPeriod from  zb_best_schema_artikel_xd b where b.best_schema_xd_id = ? and b.art_nr = ? and b.var = ? and b.gebi_nr = ?")
      pStmt.setInt(1, best_schema_xd_id)
      pStmt.setInt(2, art_nr)
      pStmt.setInt(3, varno)
      pStmt.setInt(4, gebi_nr)
      val rs = pStmt.executeQuery()
      while (rs.next()) { result = DateUtil.toSqlDate(rs.getDate("partPeriod")) } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("Getting getValidFrom failed.")
        throw sqlE
      }
      case e:Throwable => {
        log.error("Getting getValidFrom failed")
        throw e
      }
    } finally {
      log.info("getValidFrom is" + result)
    } //end of try
    result
  } 
  
  def getValidUntilScheme(best_schema_xd_id: Int, con: Connection): java.sql.Date = {
    var result: java.sql.Date = DateUtil.toSqlDate(DateUtil.getCurrentDate())
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement("select b.gueltig_bis as partPeriod from  zb_best_schema_xd b where b.best_schema_xd_id = ? ")
      pStmt.setInt(1, best_schema_xd_id)
      val rs = pStmt.executeQuery()
      while (rs.next()) { result = DateUtil.toSqlDate(rs.getDate("partPeriod")) } //end of while	
    } catch {
      case sqlE: SQLException => {
        log.error("Getting getValidFromScheme failed.")
        throw sqlE
      }
      case e:Throwable => {
        log.error("Getting getValidFromScheme failed")
        throw e
      }
    } //end of try
    result
  }   
  
  def loadOSe(best_schema_grp_xd_id: Int) = {
      
      val ( sql, list) = ("""select distinct 1 as case
     , a.best_schema_xd_id as best_schema_xd_id 
     , b.best_schema_grp_xd_id as best_schema_xd_grp_id
     , b.best_schema_grp_bez as best_schema_bez
  from zb_best_schema_xd a
     , zb_best_schema_grp_xd b
 where a.best_schema_grp_xd_id = b.best_schema_grp_xd_id
   and b.eksg_xd_id = (select z.eksg_xd_id 
                         from zb_best_schema_grp_xd  z
                            , zb_eksg_xd y
                        where 1 = 1
                          and z.eksg_xd_id = y.eksg_xd_id
                          and z.best_schema_grp_xd_id = ?)
   and trunc(sysdate) <= a.gueltig_bis"""
                           , List(best_schema_grp_xd_id))

      _load(sql,list )    

  } //end of loadAll

  def loadOSf(artvargebiList: ListBuffer[OsDetailsArticleEntity]) = {
    
    var artVarGebiNr : String = ""
      
    /* prepare eg. (ART_NR, VAR, GEBI_NR) in ((4711,1,1), (4711,1,2)) */
    artvargebiList.foreach(a => artVarGebiNr = artVarGebiNr + "(" + a.art_no +", "+ a.varnr +", "+ a.gebi_nr + "),") 
    
    if (artVarGebiNr.length()>0) { 
      artVarGebiNr = artVarGebiNr.substring(0,artVarGebiNr.lastIndexOf(","))
    }

    var art_nr 					= 0
    var var_nr					= 0
    var geb_nr 					= 0
    var best_schema_xd_id     	= 0

      for (l <- artvargebiList){
        art_nr 				= l.art_no
        var_nr 				= l.varnr
        geb_nr 				= l.gebi_nr
        best_schema_xd_id   = l.best_schema_xd_id
      }    
    
    try {
      var queryf = """
select distinct case when e.gueltig_bis >= b.zeitr_bis then 1 else 0 end case 
     , e.best_schema_xd_id as best_schema_xd_id
     , e.best_schema_grp_xd_id as best_schema_xd_grp_id
     , d.best_schema_grp_bez as best_schema_bez
     , b.projekt_xd_id
  from zb_eksg_xd a
     , zb_projekte_xd b
     , zb_projektartikel_xd c
     , zb_best_schema_grp_xd d
     , zb_best_schema_xd e
 where a.eksg_xd_id = b.eksg_xd_id
   and b.projekt_xd_id = c.projekt_xd_id
   and d.eksg_xd_id = a.eksg_xd_id
   and e.best_schema_grp_xd_id = d.best_schema_grp_xd_id
   and ( c.art_nr, c.var, c.gebi_nr )  in ( @ArtVarGebiNr )
   and c.gueltig_bis = (select max(gueltig_bis) 
                          from zb_projektartikel_xd
                         where ( art_nr, var, gebi_nr )  in ( @ArtVarGebiNr )
)""".replace("@ArtVarGebiNr", artVarGebiNr)
      
      _load(queryf, Nil)
    } catch {
      case sqlE: Exception => {
        log.error("Load all BEST_SCHEMA failed (SQL):" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Load all BEST_SCHEMA failed:" ,e)
        throw e
      }
    }
  } //end of loadAll
                                      
  def insertArticleOS(art_no: Int, varnr: Int, gebi_nr: Int, osId: Int, osGrpID: Int, userID: String, con: Connection) = {

    val insertBSAXD = """insert into zb_best_schema_artikel_xd (best_schema_artikel_xd_id      
                                      ,art_nr 
                                      ,var 
                                      ,GEBI_NR 
                                      ,BEST_SCHEMA_XD_ID 
                                      ,erst_pers_nr 
                                      ,ERST_DAT 
                                      ,AEND_PERS_NR 
                                      ,letz_aend_dat 
                                      ,gueltig_ab 
                                      ,gueltig_bis )
                                      values 
                                      (haq_seq01.nextval 
                                      ,@art_nr 
                                      ,@var 
                                      ,@gebi              
                                      ,@best_schema_xd_id
                                      ,'@userid' 
                                      ,sysdate
                                      ,'@userid'
                                      ,sysdate
                                      ,(select case 
                                          when trunc(sysdate) >= gueltig_ab and trunc(sysdate) <= gueltig_bis then trunc(sysdate+1) else gueltig_ab 
                                           end case
                                          from zb_best_schema_xd
                                         where best_schema_xd_id = @best_schema_xd_id)
                                      ,(select gueltig_bis
                                               from zb_best_schema_xd
                                               where best_schema_xd_id = @best_schema_xd_id))""".
                                               replace("@userid", userID).
                                               replace("@art_nr", art_no.toString).
                                               replace("@var", varnr.toString).
                                               replace("@gebi", gebi_nr.toString).
                                               replace("@best_schema_xd_id", osId.toString())
     

     val insertBSAVLXD = """insert into zb_best_schema_art_vl_xd (best_schema_art_vl_xd_id      
                                      ,best_schema_grp_vl_xd_id 
                                      ,best_schema_artikel_xd_id 
                                      ,erst_pers_nr 
                                      ,ERST_DAT 
                                      ,AEND_PERS_NR 
                                      ,letz_aend_dat 
                                      ,gueltig_ab 
                                      ,gueltig_bis
                                      ,export_kz)
                                      values 
                                      (har_seq01.nextval
                                      ,(select best_schema_grp_vl_xd_id from zb_best_schema_grp_vl_xd where best_schema_grp_xd_id = @grpId)
                                      ,(select max(best_schema_artikel_xd_id)
                                        from zb_best_schema_artikel_xd
                                        where art_nr = @art_nr
                                        and var = @var
                                        and gebi_nr = @gebi)
                                      ,'@userid' 
                                      ,sysdate
                                      ,'@userid' 
                                      ,sysdate 
                                      ,(select case 
                                          when trunc(sysdate) >= gueltig_ab and trunc(sysdate) < gueltig_bis then trunc(sysdate+1) else gueltig_ab 
                                           end case
                                          from zb_best_schema_xd
                                         where best_schema_xd_id = @best_schema_xd_id)
                                      ,(select gueltig_bis
                                               from zb_best_schema_xd
                                               where best_schema_xd_id = @best_schema_xd_id)
                                      ,0
                                      )""".replace("@userid", userID).
                                      replace("@art_nr", art_no.toString).
                                      replace("@var", varnr.toString).
                                      replace("@gebi", gebi_nr.toString).
                                      replace("@best_schema_xd_id", osId.toString).
                                      replace("@grpId",osGrpID.toString)
       
                                      
   try {                                   
                                     
    val exeUpdateBSAXD = con.prepareStatement(insertBSAXD)
    exeUpdateBSAXD.execute()
    
    val exeUpdateBSAVLXD = con.prepareStatement(insertBSAVLXD)
    exeUpdateBSAVLXD.execute()

    } catch {
      case sqlE: SQLException => {
        log.error("insert Article Move failed (SQL):" ,sqlE)
        log.error("insertBSAXD: " + insertBSAXD)
        log.error("insertBSAVLXD: " + insertBSAVLXD)
        //con.rollback()
        throw sqlE
      }
      case e: Exception => {
        log.error("insert Article Move failed failed:" ,e)
        log.error("insertBSAXD: " + insertBSAXD)
        log.error("insertBSAVLXD: " + insertBSAVLXD)
        //con.rollback()
        throw e
      }
    } finally {
      log.info("insertBSAXD: " + insertBSAXD)
      log.info("insertBSAVLXD: " + insertBSAVLXD)
    }
  } //end of loadAll
    
  def doExportOS(osId: Int
                ,validFrom: java.util.Date
                ,validTill: java.util.Date
                ,exportType: Int
                ,hierLfd: Option[Int]
                ,con: Connection): String = {
    
    var stmt: CallableStatement = null
    var result = ""
      
    try {
        stmt = con.prepareCall("{  ? = call zb150k01.export_152_orderscheme_new(?,?,?,?,?, 'NO')  }")
        /* Register the output values */
        stmt.registerOutParameter(1, java.sql.Types.VARCHAR)
        stmt.setInt(2, osId)
        stmt.setDate(3, DateUtil.toSqlDate(validFrom))
        stmt.setDate(4, DateUtil.toSqlDate(validTill))
        stmt.setInt(5, exportType)
        stmt.setInt(6, if (hierLfd == None) -1 else hierLfd.get)
        stmt.execute()
        val exportError = stmt.getString(1)
        result = if(exportError!=null) exportError else ""
        log.info("Export of OS done successfully!!!! " + osId)
    } catch {
      case sqlE: SQLException => {
        log.error("Export of OS Definition failed:" ,sqlE)
        log.error("Export of OS faild Result: " + result + " - OS_ID: " + osId )
        //con.rollback()
        throw sqlE
      }
      case e: Exception => {
        log.error("Update of OS Definition failed:" ,e)
        log.error("Export of OS faild Result: " + result + " - OS_ID: " + osId )
       // con.rollback()
        throw e
      }
    } finally {
      log.info("Export of OS Definition OS_ID: " + osId + " - Result: " + result  )
    } //end of try
    result
  }

  val delStmtArtVL = """DELETE FROM ZB_BEST_SCHEMA_ART_VL_XD 
                    WHERE best_schema_artikel_xd_id in (select best_schema_artikel_xd_id 
                     FROM ZB_BEST_SCHEMA_ARTIKEL_XD
                    WHERE ART_NR = ? AND VAR = ? and GEBI_NR = ? and BEST_SCHEMA_XD_ID = ?)"""  

  val delStmtArt = """DELETE FROM ZB_BEST_SCHEMA_ARTIKEL_XD
                       WHERE ART_NR = ? AND VAR = ? and GEBI_NR = ? and BEST_SCHEMA_XD_ID = ?"""  

  def deleteOSArtInfo(art_no: Int, var_nr: Int, gebi_nr: Int, osId: Int, con: Connection): Boolean = {
    var result = false
    var pStmt: PreparedStatement = null
    try {

      pStmt = con.prepareStatement(delStmtArtVL)
      pStmt.setInt(1, art_no)
      pStmt.setInt(2, var_nr)
      pStmt.setInt(3, gebi_nr)
      pStmt.setInt(4, osId)
      pStmt.execute()

      pStmt = con.prepareStatement(delStmtArt)
      pStmt.setInt(1, art_no)
      pStmt.setInt(2, var_nr)
      pStmt.setInt(3, gebi_nr)
      pStmt.setInt(4, osId)
      pStmt.execute()
      
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Article Move - Delete OS Article is failed (SQL): " ,sqlE)
        log.error("Deletion BEST_SCHEMA_ARTIKEL_XD " + delStmtArtVL)
        log.error("Deletion BEST_SCHEMA_ART_VL_XD " + delStmtArt) 
       // con.rollback()
        result = false
        throw sqlE
      }
      case e: Exception => {
        log.error("Article Move - Delete OS Article is failed(e): " ,e)
        log.error("Deletion BEST_SCHEMA_ARTIKEL_XD " + delStmtArtVL)
        log.error("Deletion BEST_SCHEMA_ART_VL_XD " + delStmtArt) 
       // con.rollback()
        result = false
        throw e
      }
    }
    finally {
        log.info("Deletion of OS Article Information [ARTICLE MOVE]: " + osId + " ART_NR " + art_no + " VAR " + var_nr + " GEBI_NR " + gebi_nr)
    } //end of try
    result
  }
 
  def updateOSArtInfo(art_no: Int, var_nr: Int, gebi_nr: Int, osId: Int, userID: String, con: Connection): Boolean = {
    var result = false
    val updateBSAXD = """update zb_best_schema_artikel_xd
				set gueltig_bis = trunc(sysdate)
				, letz_aend_dat = sysdate
				, aend_pers_nr  = '@userid'            
				where best_schema_xd_id = @best_schema_xd_id
				and (trunc(sysdate) between gueltig_ab and gueltig_bis or trunc(sysdate) < gueltig_ab)
				and art_nr = @art_nr
				and var = @var
				and gebi_nr = @gebi""".replace("@userid", userID).replace("@art_nr", art_no.toString).replace("@var", var_nr.toString).replace("@gebi", gebi_nr.toString).replace("@best_schema_xd_id", osId.toString())
     
    val updateBSAVLXD = """update zb_best_schema_art_vl_xd
						set gueltig_bis = trunc(sysdate)
						, letz_aend_dat = sysdate
						, aend_pers_nr = '@userid'
                        , export_kz = 0
						where best_schema_artikel_xd_id in (select best_schema_artikel_xd_id
						from zb_best_schema_artikel_xd 
						where best_schema_xd_id = @best_schema_xd_id
						and gueltig_bis = trunc(sysdate)
						and art_nr = @art_nr
						and var = @var
						and gebi_nr = @gebi)""".replace("@userid", userID).replace("@art_nr", art_no.toString).replace("@var", var_nr.toString).replace("@gebi", gebi_nr.toString).replace("@best_schema_xd_id", osId.toString())
    
    try {
      
      val exeUpdateBSAXD = con.prepareStatement(updateBSAXD)
      exeUpdateBSAXD.execute()
   
      val exeUpdateBSAVLXD = con.prepareStatement(updateBSAVLXD)
      exeUpdateBSAVLXD.execute()
    
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Article Move - Update OS Article is failed: " ,sqlE)
       // con.rollback()
        result = false
        throw sqlE
      }
      case e:Throwable => {
        log.error("Article Move - Update OS Article is failed: " ,e)
       // con.rollback()
        result = false
        throw e
      }
    } finally {
      log.info("Article Move - Update OS Article: " + osId + " Art_no: " + art_no + " result:" + result)
    } //end of try
    result    
  }
  
  /**
   * Prepare all records which are going to be changed Export Package needs to find export_kz != 1
   */

  def updateExportKz(osId: Int, art_nr: Int, var_nr: Int, gebi_nr: Int, userID: String, con: Connection): Boolean = {
    
    var result = false
    
    val updateBSAVLXD = """update zb_best_schema_art_vl_xd set letz_aend_dat = sysdate, aend_pers_nr = '@userid', export_kz = 2
                           where 1=1 and nvl(export_kz,0) != 2 and best_schema_artikel_xd_id in (select best_schema_artikel_xd_id
                           from zb_best_schema_artikel_xd where best_schema_xd_id = @best_schema_xd_id
                           and art_nr = @art_nr and var = @var_nr and gebi_nr = @gebi_nr)"""
                           .replace("@userid", userID)
                           .replace("@best_schema_xd_id", osId.toString())
                           .replace("@art_nr", art_nr.toString())
                           .replace("@var_nr", var_nr.toString())
                           .replace("@gebi_nr", gebi_nr.toString())
                           
                           
    try {
      val exeUpdateBSAVLXD = con.prepareStatement(updateBSAVLXD)
      exeUpdateBSAVLXD.execute()
      result = true
    } catch {
      case sqlE: SQLException => {
        log.error("Article Move - Reset EXPORT_KZ failed(sql): " ,sqlE)
        log.error("Article Move updateBSAVLXD " + updateBSAVLXD)
        //con.rollback()
        result = false
        throw sqlE
        
      }
      case e:Throwable => {
        log.error("Article Move - Reset EXPORT_KZ failed(e): " ,e)
        log.error("Article Move updateBSAVLXD " + updateBSAVLXD)
        //con.rollback()
        result = false
        throw e
      }
    } finally {
      log.info("Article Move - Update Export KZ: " + osId)      
    } //end of try
    result    
  }
}

@serializable
case class ArtNoEntity(var artnr: Int) extends Persistable[ArtNoEntity] {
  val tablename = ""
}
