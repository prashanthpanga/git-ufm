package net.metrosystems.ufm.pricemaintenance

import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.pricemaintenance.entity.{ PMSelFilterEntity, PMEntity }
import net.metrosystems.base.web.session.RootSession
import java.util.regex.Pattern
import net.metrosystems.base.web.RootApp

@serializable
class PMValidation(parent: PMScreen) {

  /**
   * To check whether the given filter criteria is valid or not
   */
  def isValidFilterCriteria(fltrEnty: PMSelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    val adlFltrNumPattern = Pattern.compile("[<;>;%]?=?[\\d+\\;+\\,+\\' '?]+%?")
       if ((fltrEnty.puar == 0 || fltrEnty.puar.toString().trim().equals(""))){
      sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    }else if (fltrEnty.validFrom == null) {
      sb = new StringBuffer(parent.getKeyVal("ValidFromMandatory"))
    } else if (fltrEnty.validFrom != null && fltrEnty.validFrom.compareTo(DateUtil.infiniteUtilDate) > 0) {
      sb = new StringBuffer(parent.getKeyVal("ValidFromMustLessThanMAX_DATE"))
    } else if (fltrEnty.artNos != null && !fltrEnty.artNos.equalsIgnoreCase("") && adlFltrNumPattern.matcher(fltrEnty.artNos.toString()).matches() == false) {
      sb = new StringBuffer(parent.getKeyVal("pmArtCriteria"))
    } else if (fltrEnty.supNos != null && !fltrEnty.supNos.equalsIgnoreCase("") && adlFltrNumPattern.matcher(fltrEnty.supNos.trim()).matches() == false) {
      sb = new StringBuffer(parent.getKeyVal("pmSupCriteria"))
    }
    sb
  }

  def isValidEditCriteria(editEnty: PMEntity): StringBuffer = {
    var sb = new StringBuffer()
    val bubp = editEnty.bubp
    val validFrom = editEnty.validFrom
    val validTo = editEnty.validTo
    if (bubp == null || bubp.equals("")) {
      sb.append(parent.getKeyVal("priceMandatory"))
    } else if (!isValidBubp(bubp.toString())) {
      sb = new StringBuffer(parent.getKeyVal("invalidPrice"))
    } else if (bubp.toDouble < 0) {
      sb.append(parent.getKeyVal("priceCannotbrNegative"))
    } else if (bubp.toDouble == 0) {
      sb.append(parent.getKeyVal("priceShouldGraterThenZero"))
    } else if (bubp.toDouble > 1000000) {
      sb.append(parent.getKeyVal("priceShouldNotGraterThenMaxRange"))
    } else if (validFrom == null) {
      sb.append(parent.getKeyVal("ValidFromMandatory"))
    } else if (validFrom != null && validFrom.compareTo(DateUtil.getCurrentDate()) < 0) {
      sb.append(parent.getKeyVal("ValidFromMustGraterThanSysdate"))
    } else if (validFrom != null && validTo != null && validFrom.compareTo(DateUtil.infiniteUtilDate) > 0) {
      sb.append(parent.getKeyVal("ValidFromMustLessThanMAX_DATE"))
    } else if (validFrom != null && validTo != null && validTo.compareTo(DateUtil.getCurrentDate()) < 0) {
      sb.append(parent.getKeyVal("ValidToMustGraterThanSysdate"))
    } else if (validTo == null) {
      sb.append(parent.getKeyVal("ValidToMandatory"))
    } else if (validFrom != null && validTo != null && validFrom.compareTo(validTo) > 0) {
      sb.append(parent.getKeyVal("ValidToMustGreaterThanValidFrom"))
    } else if (validFrom != null && validTo != null && validFrom.compareTo(DateUtil.infiniteUtilDate) > 0) {
      sb.append(parent.getKeyVal("ValidFromMustLessThanMAX_DATE"))
    } else if (validFrom != null && validTo != null && validTo.compareTo(DateUtil.infiniteUtilDate) > 0) {
      sb.append(parent.getKeyVal("ValidToMustLessThanMAX_DATE"))
    } else sb = null
    sb
  }

  def isValidBubp(price: String): Boolean = {
    var result = true
    try {
      price.toDouble
    } catch {
      case ex: NumberFormatException => result = false
      case _: Exception =>  result = false 
    }
     result
  }
  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getPMUserRole: Int = {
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
    if (parent.lbPMArtList.size > 1000) parent.showMsg("The query returns more than 1000 results. Please limit your choice using the filter function!", "info")
  }

  def getFormatedDate(st: String) = {
    val result = (st == null || st.trim().isEmpty()) match {
      case true => DateUtil.formatDate(DateUtil.today)
      case _ => {
        try {
          RootApp.dateFormat.parse(st) 
        } catch {
          case e:Exception => log.error("Unable to parse date string:" + st,e) 
        } //end of try.
      }
    }
    result
  }
}//end class