package net.metrosystems.ufm.common.masterdata
import net.metrosystems.base.persistence.Persistable

@serializable
case class EksgVo(var eksg: Int) extends Persistable[EksgVo] {
  val tablename = "zb_eksg_xd"
}