package net.metrosystems.ufm.palfactor

import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.palfactor.entity.PalFactorSelFilterEntity
import java.util.regex.Pattern

@serializable
class PalFactorValidation(parent: PalFactorScreen) {
  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getPFUserRole: Int = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = parent.getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN) || lbUsrRoles.contains(UserRole.CM) || lbUsrRoles.contains(UserRole.SC)) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)) {
        usrRole = UserRole.READ
      } else {
        usrRole = UserRole.NOACCESS
      }
    } catch {
      case e: Throwable => log.error("getPMOrdUserRole operation is failed:" ,e)
    } finally { log.info("getPMOrdUserRole status:" + usrRole) }

    usrRole
  } //end of getPMOrdUserRole

     def DisplayMsg = {
    log.debug("PM  DisplayMsg triggered")
    if (parent.lbPFArtList.size > 1000) parent.showMsg("The query returns more than 1000 results. Please limit your choice using the filter function!", "info")
  }
     
     
  /**
   * To check whether the given filter criteria is valid or not
   */
  def isValidFilterCriteria(fltrEnty: PalFactorSelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    val adlFltrNumPattern = Pattern.compile("[<;>;%]?=?[\\d+\\;+\\,+\\' '?]+%?")
        if ((fltrEnty.puar == 0 || fltrEnty.puar.toString().trim().equals(""))){
      sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    }else if (fltrEnty.artNos != null && !fltrEnty.artNos.equalsIgnoreCase("") && adlFltrNumPattern.matcher(fltrEnty.artNos.toString()).matches() == false) {
      sb = new StringBuffer(parent.getKeyVal("pfArtCriteria"))
    } else if (fltrEnty.supNos != null && !fltrEnty.supNos.equalsIgnoreCase("") && adlFltrNumPattern.matcher(fltrEnty.supNos.trim()).matches() == false) {
      sb = new StringBuffer(parent.getKeyVal("pfSupCriteria"))
    }else if ((fltrEnty.artNos==null || fltrEnty.artNos.isEmpty())&& (fltrEnty.supNos==null || fltrEnty.supNos.isEmpty())){
      sb = new StringBuffer(parent.getKeyVal("pfArtSupCriteria"))
    }
    sb
  }


}