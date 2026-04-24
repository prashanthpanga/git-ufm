package net.metrosystems.ufm.supplierassignment

import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
//import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.supplierassignment.entity.SASelFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.SASuppSrchRsltEntity
import net.metrosystems.ufm.supplierassignment.entity.SASuppSrchFilterEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.UFMLogger
import SAValidation.log 

object SAValidation {
	val log = UFMLogger.namedLog(classOf[SAValidation].getCanonicalName())	
}

@serializable
class SAValidation(parent: SAScreen) {

  /**
   * To check whether the given additional filter criteria is valid or not
   */
  def isValidAdlCriteriaString(criteria: String): Boolean = {
    var isNum = true
    val wordsArray = criteria.split("[ ,;]+")
    for (word <- wordsArray) try { word.toInt } catch { case e: Throwable => { isNum = false } }
    isNum
  } //end of isValidAdlFilterString

  /**
   * To check whether the given additional filter criteria is valid or not
   * for
   */
  def isValidAdlFilterCriteria(sasEntity: SASelFilterEntity): StringBuffer = {
    var sb:StringBuffer = null 

    if (sasEntity.sgNo != null && !(sasEntity.sgNo.trim().equals(""))&& !isValidAdlCriteriaString(sasEntity.sgNo)) {
      sb = new StringBuffer(parent.getKeyVal("adlCriteriaIsNotValid"))  
    }
    else if ( sasEntity.artNo != null && !(sasEntity.artNo.trim().equals(""))&& !isValidAdlCriteriaString(sasEntity.artNo)) {
    sb = new StringBuffer(parent.getKeyVal("adlCriteriaIsNotValid"))
    }
    else  if (sasEntity.subSysNo != null && !(sasEntity.subSysNo.trim().equals(""))&& !isValidAdlCriteriaString(sasEntity.subSysNo)) {
   sb = new StringBuffer(parent.getKeyVal("adlCriteriaIsNotValid"))
    }
    else  if (sasEntity.supp != null && !(sasEntity.supp.trim().equals(""))&& !isValidAdlCriteriaString(sasEntity.supp)) {
   sb = new StringBuffer(parent.getKeyVal("adlCriteriaIsNotValid"))
    } else sb = null
    sb
  }//end of isValidAdlFilterCriteria
  /**
   * to check given filter criteria in valid or not
   *
   */
  def isValidFilterCriteria(sasEntity: SASelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    val adlCriteria = isValidAdlFilterCriteria(sasEntity)
    if(sasEntity.projektID == 0 ) sb = new StringBuffer(parent.getKeyVal("proReq"))
    else if ((sasEntity.puar == 0 || sasEntity.puar.toString().trim().equals(""))) sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    else if(!(sasEntity.status == RootAppConstants.INWORK || sasEntity.status == RootAppConstants.CLOSED))sb = new StringBuffer(parent.getKeyVal("proStatusNtValid"))
    else if(sasEntity.orderDay == null)sb = new StringBuffer(parent.getKeyVal("ordDayReq"))
    else if(sasEntity.orderDay != null && DateUtil.isFutureDate(sasEntity.orderDay))sb = new StringBuffer(parent.getKeyVal("ordDayNtInFuture"))//ordDayNtB4ProStartDate
    else if(sasEntity.proValidFrom != null && sasEntity.orderDay.compareTo(sasEntity.proValidFrom) < 0)sb = new StringBuffer(parent.getKeyVal("ordDayNtB4ProStartDate"))
    else if(sasEntity.deliveryDaySID == null || sasEntity.deliveryDaySID.trim().equals("") ) sb = new StringBuffer(parent.getKeyVal("delDaySidReq"))
   /* else if(sasEntity.deliveryDayDC == null )sb = new StringBuffer(parent.getKeyVal("delDayDcReq"))
    else if(sasEntity.deliveryDayDC.compareTo(sasEntity.orderDay) < 0
        || parent.session.dateFormat.parse(sasEntity.deliveryDaySID).compareTo(sasEntity.deliveryDayDC) < 0 )sb = new StringBuffer(parent.getKeyVal("delDayDcNtValid"))
  */  else if(adlCriteria != null) sb = adlCriteria
    else sb = null
    sb
  } //end of isValidSupCriteria

 
  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getSAUserRole: Int = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = parent.getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN) || lbUsrRoles.contains(UserRole.CM) || lbUsrRoles.contains(UserRole.SC)) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)) {
        usrRole = UserRole.READ
      } else usrRole = UserRole.NOACCESS
    } catch {
      case e: Throwable => log.error("getSAUserRole operation is failed:" ,e)
    } finally { log.debug("getSAUserRole status:" + usrRole) }

    usrRole
  } //end of getSAUserRole
  
  /**
   * to check correctness of given supplier criteria
   *
   */
  def isValidSupCriteria(fltrEnty: SASuppSrchFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if ((fltrEnty.supNo == null || fltrEnty.supNo.toString.trim().equals(""))
      && (fltrEnty.supName == null || fltrEnty.supName.trim().equals(""))) {
      sb = new StringBuffer(parent.getKeyVal("noSupCriteria"))
    } else sb = null
    sb
  } //end of isValidSupCriteria

}//end class