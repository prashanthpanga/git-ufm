//package net.metrosystems.ufm.totalOrderAmount
//
//import java.sql.ResultSet
//
//import scala.annotation.serializable
//
//import net.metrosystems.base.persistence.Persistable
//import net.metrosystems.base.persistence.DBGlue
//import net.metrosystems.base.web.session.RootSessionGlue
//
//@serializable
//class TotalOrderAmountGlue extends DBGlue[EksgVo] {
//  val usrSessionGlue = new RootSessionGlue()
//  def defaultMapping = (rs: ResultSet) => new EksgVo(rs.getInt("VALUE"))
//  def loadEKSG() = _load(usrSessionGlue.puarWithOrder, Nil)
//  def loadAll() = loadEKSG
//  def save() = {}
//  def load(id: Int) = _load(usrSessionGlue.puarWithOrder, List(id)).head
//  def save(entity: EksgVo) = {}
//  def update(entity: EksgVo) = {}
//}
//
////@serializable
////case class EksgVo(var eksg: Int) extends Persistable[EksgVo] {
////  val tablename = "zb.temp_mbo"
////}