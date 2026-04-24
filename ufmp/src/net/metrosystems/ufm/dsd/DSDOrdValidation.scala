package net.metrosystems.ufm.dsd

import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.dsd.entity.DSDOrdSelFilterEntity
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.dsd.entity.DSDOrdEntity
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils

@serializable
class DSDOrdValidation(parent: DSDOrdScreen) {

  /**
   * To check whether the given filter criteria is valid or not
   */
  def isValidFilterCriteria(fltrEnty: DSDOrdSelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    val dateFormat = DateUtil.dateFormat
    if (fltrEnty.orderNo == null || fltrEnty.orderNo.trim().equals("")) {
      if (fltrEnty.sid == 0) sb = new StringBuffer(parent.getKeyVal("storeReq"))
      else if ((fltrEnty.delDay == null || fltrEnty.delDay.toString().trim().equals("")) && (fltrEnty.supNo == null || fltrEnty.supNo.trim().equals("")))
        sb = new StringBuffer(parent.getKeyVal("ReqDelAndSupOrOrd"))
      else if (fltrEnty.delDay == null || fltrEnty.delDay.toString().trim().equals(""))
        sb = new StringBuffer(parent.getKeyVal("delvDayReq"))
      else if (isValidPuarCriteria(fltrEnty) != null)
        sb = isValidPuarCriteria(fltrEnty)
      else if (isValidSupCriteria(fltrEnty) != null)
        sb = isValidSupCriteria(fltrEnty)
      else if (isValidSupCriteria(fltrEnty) == null && (fltrEnty.supNo == null || fltrEnty.supName == null))
        sb = new StringBuffer(parent.getKeyVal("suppValidateReq"))
      else if (DateUtil.isPastDate(fltrEnty.delDay) && (fltrEnty.ordLst == null || fltrEnty.ordLst.equals(""))) {
        sb = new StringBuffer(parent.getKeyVal("selPastExpOrd"))
      } else if (fltrEnty.artNos != null && !(fltrEnty.artNos.trim().equals(""))) {
        if (!isValidAdlCriteria(fltrEnty.artNos)) sb = new StringBuffer(parent.getKeyVal("artCriteriaIsNotValid"))
      } else if (fltrEnty.subsysNos != null && !(fltrEnty.subsysNos.trim().equals(""))) {
        if (!isValidAdlCriteria(fltrEnty.subsysNos)) sb = new StringBuffer(parent.getKeyVal("artCriteriaIsNotValid"))
      }else
        sb = null
    } else {
     if (!UFMUtils.checkIfLong(fltrEnty.orderNo)) sb = new StringBuffer(parent.getKeyVal("invalidOrdNo"))
      else if (fltrEnty.artNos != null && !(fltrEnty.artNos.trim().equals("")))
        if (!isValidAdlCriteria(fltrEnty.artNos)) sb = new StringBuffer(parent.getKeyVal("artCriteriaIsNotValid"))
       else if (fltrEnty.subsysNos != null && !(fltrEnty.subsysNos.trim().equals("")))
        if (!isValidAdlCriteria(fltrEnty.subsysNos)) sb = new StringBuffer(parent.getKeyVal("artCriteriaIsNotValid"))
         else
          sb = null
    }
    sb
  } //end of isValidFilterCriteria

  /**
   * to check correctness of given supplier criteria
   *
   */
    def isValidPuarCriteria(fltrEnty: DSDOrdSelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if ((fltrEnty.puar == 0 || fltrEnty.puar.toString().trim().equals(""))){
      sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    } else sb = null
    sb
  } //end of isValidPuarCriteria
    
  def isValidSupCriteria(fltrEnty: DSDOrdSelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if ((fltrEnty.supNo == null || fltrEnty.supNo.trim().equals(""))
      && (fltrEnty.supName == null || fltrEnty.supName.trim().equals(""))) {
      sb = new StringBuffer(parent.getKeyVal("noSupCriteria"))
    } else sb = null
    sb
  } //end of isValidSupCriteria

  /**
   * To check given order no is not empty  or not
   */
  def isValidOrderNo(orderNo: String) = {
    if (orderNo == null || orderNo.trim().equals("")) false else true
  } //end of isValidOrderNo

  /**
   * To check whether the given additional filter criteria is valid or not
   */
   def isValidAdlCriteria(criteria: String): Boolean = {
    var result = true
    val wordsArray = criteria.split("[ ,;]+")
    for (word <- wordsArray) try { word.toInt } catch { case e:Throwable => { result = false } }
    result
  } //end of isValidAdlFilterString

  /**
   * Get the existing  orders status
   * [DSD_ORD_OPEN, DSD_ORD_NOTIFIED, DSD_ORD_EXPORTES]
   */
  def getCurrentStatus(lbDsdArtList: ListBuffer[DSDOrdEntity]): String = {if (!lbDsdArtList.isEmpty) lbDsdArtList.head.status else "NONE" } //end of getCurrentStatus

  /**
   * Validations for orders list submit button
   */
  def isValidOrdLstCriteria(fltrEnty: DSDOrdSelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if (fltrEnty.delDay == null || fltrEnty.delDay.toString().trim().equals(""))
      sb = new StringBuffer(parent.getKeyVal("delvDayReq"))
    else if (fltrEnty.supNo == null || fltrEnty.supNo.trim().equals(""))
      sb = new StringBuffer(parent.getKeyVal("suppNoReq"))
    else
      sb = null
    sb
  }

  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getDsdUserRole: Int = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = parent.getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN) || lbUsrRoles.contains(UserRole.CM) || lbUsrRoles.contains(UserRole.STORE2) || lbUsrRoles.contains(UserRole.SC)) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)) {
        usrRole = UserRole.READ
      } else {
        usrRole = UserRole.NOACCESS
      }
    } catch {
      case e: Throwable => log.error("getDsdOrdUserRole operation is failed:" ,e)
    } finally { log.debug("getDsdOrdUserRole status:" + usrRole) }

    usrRole
  } //end of getDsdOrdUserRole

}//end class