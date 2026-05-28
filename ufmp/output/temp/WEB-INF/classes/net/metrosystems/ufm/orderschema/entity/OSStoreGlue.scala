package net.metrosystems.ufm.orderschema.entity

import java.sql.ResultSet

import scala.annotation.serializable

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log

class OSStoreGlue extends DBGlue[OSStoreEntity] {

  log.debug("call OSGroupStoreGlue")

  def defaultMapping = (rs: ResultSet) => new OSStoreEntity(
      true, 
      rs.getInt("group_assign_id"), 
      Option(rs.getInt("group_id")), 
      Option(rs.getInt("sid")), 
      rs.getString("sid_desc"), 
      Option(rs.getInt("hier_lfd")))

  // get all Info related to one StoreGroup
  def load(id: Int) = _load("select a.bkz_grp_zuord_xd_id group_assign_id, a.bkz_grp_xd_id group_id " +
        " , b.bkz sid, b.bname sid_desc, a.hier_lfd hier_lfd  from ZB_BKZ_GRP_ZUORD_XD a, zb_rt_bkz2_view b " +
        " where a.hier_lfd = b.hier_lfd " +
        " and trunc(sysdate) between gueltig_ab and gueltig_bis" +
        " MISSSING: union with seleciton in OSzentralTable ", List(id)).head
  
  def save() = {}

  def loadAll() = {
    try {
      _load("select a.bkz_grp_zuord_xd_id group_assign_id, a.bkz_grp_xd_id group_id " +
        " , b.bkz sid, b.bname sid_desc, a.hier_lfd hier_lfd  from ZB_BKZ_GRP_ZUORD_XD a, zb_rt_bkz2_view b " +
        " where a.hier_lfd = b.hier_lfd and trunc(sysdate) between gueltig_ab and gueltig_bis", Nil)
    } catch {
      case sqlE: Exception => {
        log.error("Load all OrderSchema-Group failed (SQL):" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Load all OrderSchema-Group failed:" ,e)
        throw e
      }
    }
  } //end of loadAll

  def save(entity: OSStoreEntity) = {
    try {
      _save("INSERT INTO ZB_BKZ_GRP_ZUORD_XD " +
        "(BKZ_GRP_ZUORD_XD_ID,BKZ_GRP_XD_ID,HIER_LFD,ERST_PERS_NR,ERST_DAT,AEND_PERS_NR,LETZ_AEND_DAT) values " +
        "(HAX_SEQ01.nextval  , ? , ? , 'Test', sysdate,  'Test', sysdate )", List(entity.bkz_group_id, entity.hier_lfd))
    } catch {
      case sqlE: Exception => {
        log.error("Save OS-MaintenanceGroup is failed: for GroupName [" + entity.bkz_group_id + "]" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Save OS-MaintenanceGroup is failed: for GroupName [" + entity.bkz_group_id + "]" ,e)
        throw e
      }
    }
  } //end of save

  log.debug("leave OSGroupStoreGlue")

}