package net.metrosystems.test
import java.sql.ResultSet

import java.util.Date

import net.metrosystems.base.persistence.DBGlue;
import net.metrosystems.base.persistence.Persistable;
import net.metrosystems.base.persistence.RawORM

import net.metrosystems.base.persistence.DBConnector
import java.sql.Connection

@serializable
class GlueTestGlue extends DBGlue[GlueTesEntity] {
 
  
 def defaultMapping = (rs: ResultSet) => new GlueTesEntity(rs.getInt("projekt_vl_xd_id"), rs.getInt("vl_id"), rs.getString("erst_pers_nr"))

  def load(id: Int) = _load("SELECT * from zb.temp_mbo where erst_pers_nr =?", List(id)).head
  def loadAll() = _load("SELECT * from zb.temp_mbo ", Nil)

  def save(entity: GlueTesEntity) = _save("insert into zb.temp_mbo (projekt_vl_xd_id, vl_id, erst_pers_nr) values ( ? , ?, ? ) ",
      List(entity.projekt_vl_xd_id ,entity.vl_id, entity.erst_pers_nr))

  def update(entity: GlueTesEntity)  ={}
//    _save(" into zb.temp_mbo ( name, birthDate) values ( ? , ? ) ",
//    List(entity.name, entity.birthDate))

}

@serializable
case class GlueTesEntity(var projekt_vl_xd_id: Int, var vl_id: Int, var erst_pers_nr: String) extends Persistable[GlueTesEntity] {
  val tablename = "zb.temp_mbo"
}