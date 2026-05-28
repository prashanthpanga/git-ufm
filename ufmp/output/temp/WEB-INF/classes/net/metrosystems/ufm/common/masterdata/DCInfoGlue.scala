package net.metrosystems.ufm.common.masterdata

import java.sql.{ResultSet, SQLException}
import scala.annotation.serializable
import scala.collection.immutable.HashMap
import net.metrosystems.base.persistence.{DBGlue, Persistable}
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import java.sql.PreparedStatement

@serializable
class DCInfoGlue extends DBGlue[DCInfoEntity] {
  def defaultMapping = (rs: ResultSet) => new DCInfoEntity(
    rs.getInt("dc_nr"),
    rs.getString("dc_name"))
  /* The below query is commented out and defined new sql's to load only the valid dc's of UFM Plus*/
  //val dcInfoQry = " SELECT zl.lief_nr dc_nr, zl.lager_name dc_name FROM zb_laeger zl "
  
  val sbDCInfoQry1 = new StringBuffer()
  val sbDCInfoQry2 = new StringBuffer()
  
  var qryspecialLiefKZ = """select C_VALUE as VALUE from c02_parameters where structure = 'ZB' and name = 'CONSIDER_SPECIAL_LIEF_KZ' """
  
  def getSpecialLiefKZ()= {
     var flagValue:String = "EMPTY"
     val con = RootApp.datasource.getConnection()
     var stmnt: PreparedStatement = null
     var rs: ResultSet = null
     try
     {
      stmnt = con.prepareStatement(qryspecialLiefKZ)
      rs = stmnt.executeQuery()
      while (rs.next()) {
        val splLiefKZ = rs.getString("VALUE")
        if (splLiefKZ!=null && !(splLiefKZ.trim().equals("")))
        flagValue = splLiefKZ.toString().trim()
      } //end of while
      
      if (rs != null) rs.close()
     }catch {
      case sqlE: SQLException => {
        log.error("SQL EXCEPTION IN getSpecialLiefKZ() :" , sqlE)
      }
      case e: Throwable => {
        log.error("EXCEPTION IN getSpecialLiefKZ() :" , e)
      }
    } finally {
      if (rs != null) rs.close()
      if (stmnt != null) stmnt.close()
      if (con != null) con.close
    } //end of try       
    flagValue
  } //end of getSpecialLiefKZ
  
  sbDCInfoQry1.append(" select distinct al.lief_nr dc_nr ,zl.lager_name  dc_name" 
            + " from li_allg al, ZB_LI_DISPO ld, zb_laeger zl" 
            + " where zl.lief_nr = al.lief_nr" 
            + " and al.lief_nr = ld.lief_nr" 
            + " and ld.kz_crossdocking = 5" 
            + " and al.lief_art IN ('I', 'L','" + getSpecialLiefKZ.toString() 
            + "')"
            + " and trunc(sysdate) between trunc(ld.gueltig_ab) and trunc(ld.gueltig_bis)" 
            + " and trunc(sysdate) between trunc(al.gueltig_ab) and trunc(al.gueltig_bis)" )
  					
  sbDCInfoQry2.append(" select distinct al.lief_nr dc_nr ,zl.lager_name  dc_name"
  					+ " from li_allg al, ZB_LI_DISPO ld, zb_laeger zl"
  					+ " where zl.lief_nr = al.lief_nr"
  					+ " and al.lief_nr = ld.lief_nr"
  					+ " and ld.kz_crossdocking = 5" 
  					+ " and al.lief_art IN ('I', 'L','" + getSpecialLiefKZ.toString() 
            + "')"
  					+ " and trunc(sysdate) between trunc(ld.gueltig_ab) and trunc(ld.gueltig_bis)"
  					+ " and trunc(sysdate) between trunc(al.gueltig_ab) and trunc(al.gueltig_bis)"
  					+ " and  zl.lief_nr = ?")  					

  val dcInfoQry = sbDCInfoQry1.toString()
  val dcInfoQry2 = sbDCInfoQry2.toString()

  def load(dcNr: Int) = _load(dcInfoQry2, List(dcNr)).head

  def loadAll() = _load(dcInfoQry, Nil)

  def save() = {}
  def save(entitiy: DCInfoEntity) = {}
  def update(entity: DCInfoEntity) = {}

  def getDCInfoMap(): HashMap[Int, DCInfoEntity] = {
    var hmDcInfo = new HashMap[Int, DCInfoEntity]()
    val con = RootApp.datasource.getConnection()
    try {
      val stmnt = con.prepareStatement(dcInfoQry)
      val rs = stmnt.executeQuery()
      while (rs.next()) {
        val dcNr = rs.getInt("dc_nr")
        val dcName = rs.getString("dc_name")
        hmDcInfo += dcNr -> new DCInfoEntity(dcNr, dcName)
      } //end of while

      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => {
        log.error("Load DC master data failed(" + hmDcInfo + ")" ,sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("Load DC master failed(" + hmDcInfo + ")" ,e)
        throw e
      }
    } finally {
      if (con != null) con.close()
    } //end of try
    log.info("@@@@In-memory DC master data loaded")
    return hmDcInfo
  }
}

@serializable
case class DCInfoEntity(
  var dcNr: Int,
  var dcName: String) extends Persistable[ArticleInfoEntity] {
  val tablename = "zb_laeger"
  
}


