package net.metrosystems.ufm.orderschema.entity

import java.sql.ResultSet

import scala.annotation.serializable

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log

class OsArticleGlue extends DBGlue[OSArticleEntity] {

  log.debug("call OSArticleSearchGlue")

  def defaultMapping = (rs: ResultSet) => new OSArticleEntity(rs.getInt("art_nr"), rs.getString("art_bez"), rs.getString("sorten_text"), rs.getInt("var"), rs.getInt("gebi_nr"),
    false)

  def load(id: Int) = _load("", List(id)).head
  def save() = {}
  def save(entitiy: OSArticleEntity) = {}
  def update(entity: OSArticleEntity) = {}

  def loadAll() = {
    try {
      _load("""select av.art_nr, av.art_bez, av.sorten_text, av.var, av.gebi_nr
				from zb_artikel_view av
				where sysdate between av.maj_gueltig_ab and av.maj_gueltig_bis
				and sysdate between av.max_gueltig_ab and av.max_gueltig_bis
				and sysdate between av.mam_gueltig_ab and av.mam_gueltig_bis""", Nil)
    } catch {
      case sqlE: Exception => {
        log.error("Load all Articles failed (SQL):" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Load all Articles failed:" ,e)
        throw e
      }
    }
  } //end of loadAll

}