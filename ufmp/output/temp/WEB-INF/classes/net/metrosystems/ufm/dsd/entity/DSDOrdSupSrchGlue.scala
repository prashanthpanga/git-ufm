package net.metrosystems.ufm.dsd.entity
import net.metrosystems.base.persistence.DBGlue
import java.sql.{ResultSet,SQLException}
import java.util.Date
import net.metrosystems.base.util.UFMLogger.log

class DSDOrdSupSrchGlue(fltrEnty: DSDOrdSelFilterEntity) extends DBGlue[DSDOrdSupRsltEntity] {
  log.debug("call SuplrSearchGlue")

  def defaultMapping = (rs: ResultSet) => new DSDOrdSupRsltEntity(rs.getInt("lief_nr"),
		  														rs.getString("match_name"))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: DSDOrdSupRsltEntity) = {}
  def update(entity: DSDOrdSupRsltEntity) = {}
  def loadAll = _load("", Nil)
  
  def getResults(): List[DSDOrdSupRsltEntity] = {
    try {
      log.debug(getQuery())
      _load(getQuery(), Nil)
    } catch {
      case sqlE: SQLException => {
        log.error("Query:" + getQuery())
        log.error("Load all Articles failed (SQL):" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Query:" + getQuery())
        log.error("Load all Articles failed:" ,e)
        throw e
      }
    }
  } //end of getResults()

  /**
   * Get the required query for supplier search
   * The return query might be depends on the parent screen, which will be given as a parameter
   */
  def getQuery(): String = {
    var sb: StringBuffer = new StringBuffer("")
    sb.append(dsdSupQueryMain).append(fltrEnty.getClause())
    sb.append(dsdSupQueryInner).append(fltrEnty.getInnerClause())
    sb.toString()
  }//end of getQuery

  var dsdSupQueryMain = """
		  						SELECT distinct(li.lief_nr) , li.match_name 
		  						FROM li_lieferant li, li_allg liallg, ma_var_gebi_lief lief, ma_ww_dat art, ma_gebinde gebi, ma_var_dat var, 
                 				(SELECT art_nr, var, gebi_nr, lief_nr, sperr2.hier_lfd
                                FROM (SELECT ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr, ma.hier_lfd, 
                                LAG ( ma.hier_lfd, 1) 
		  						OVER (PARTITION BY ma.art_nr, ma.var, ma.gebi_nr, ma.lief_nr ORDER BY ma.hier_lfd,ma.gueltig_ab) previous_vl 
                                FROM ma_hier_var_gebi_lief_dat ma, rt_vl2 vl 
                                WHERE ma.hier_lfd IN (0, vl.hier_lfd)
		  				"""

  var dsdSupQueryInner = """
    							) sperr2, rt_vl2 vl2  
                				WHERE (sperr2.hier_lfd = 0 OR sperr2.hier_lfd = vl2.hier_lfd) 
                				AND previous_vl IS NULL 
         						) sperr 
                 				WHERE gebi.kz_ek = 1 
                 				AND li.lief_nr = liallg.lief_nr 
                 				AND art.art_nr = gebi.art_nr 
                 				AND art.art_nr = var.art_nr 
                 				AND lief.art_nr = art.art_nr 
                 				AND lief.var = var.var 
                 				AND lief.gebi_nr = gebi.gebi_nr 
                 				AND li.lief_nr = lief.lief_nr 
                 				AND sperr.art_nr = lief.art_nr 
                 				AND sperr.var = lief.var 
                 				AND sperr.gebi_nr = lief.gebi_nr 
                 				AND li.lief_nr = sperr.lief_nr 
     							AND liallg.loesch_kz = 0 
     							AND liallg.lief_art not in('I','L')
    					"""
    
}