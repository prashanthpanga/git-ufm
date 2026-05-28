package net.metrosystems.ufm.common.masterdata

import net.metrosystems.base.persistence.Persistable
import net.metrosystems.base.web.RootAppConstants
import java.util.Date

@serializable
case class AssortmentEntity(
  var projektID: Int,
  var assrtName: String,
  var puar: Int,
  var assortType: Int,
  var accessRight: Int = RootAppConstants.PUAR_NO_ACCESS,
  var validFrom: Date = new Date,
    var validUntil: Date = new Date) extends Persistable[AssortmentEntity] {
  val tablename = "ZB_PROJEKTE_XD"
  var status: String = ""
  var isSplitAllowed: Boolean = false
  var COTTime1: String = ""
  var COTTime2: String = " "
  var isAutoExpAllowed: Boolean = _
  var pushThrough: Boolean =  false
  var isvalidDSDAsstrt: Boolean = true
}

