package net.metrosystems.ufm.ordermaintenance

import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.ufm.stockorder.entity.StkOrdSelectedFilterEntity
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.user.UserRole
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.common.masterdata.AssortmentEntity

/**
 * A util class which holds all the validations related to Order Maintenance.
 */
@serializable
class OMValidation(ms: OMScreen) { 
  
  /**
   * To check whether the given PUAR is valid or not  
   */
   def isValidPuarCriteria(filterEnty: OMFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if ((filterEnty.puar == 0 || filterEnty.puar.toString().trim().equals(""))){
      sb = new StringBuffer(ms.getKeyVal("puarMustSel"))
    } else sb = null
    sb
  } //end of isValidPuarCriteria
  
  
  /**
   * To check whether the given additional filter criteria is valid or not
   */
  def isValidAdlCriteriaString(criteria: String): Boolean = {
    var result = true
    val wordsArray = criteria.split("[ ,;]+")
    for (word <- wordsArray) 
      try { 
        word.toInt 
      } catch { 
        case e: Throwable => { 
          result = false   
        } 
      }
    result
  } //end of isValidAdlFilterString

  /**
   * To check whether the given additional filter criteria is valid or not
   */
  def isValidAdlFilterCriteria(filterEnty: StkOrdSelectedFilterEntity): StringBuffer = {
    var sb = new StringBuffer()
    val msg = ms.getKeyVal("additialCriteriaIsNotValid")
    (filterEnty.sgNr != null && !(filterEnty.sgNr.trim().equals("")) && !isValidAdlCriteriaString(filterEnty.sgNr)) match {
      case true => sb.append(msg)
      case false => {
        (filterEnty.artNr != null && !(filterEnty.artNr.trim().equals("")) && isValidAdlCriteriaString(filterEnty.artNr)) match {
          case true  => sb.append(msg)
          case false => {
            (filterEnty.subSysNr != null && !(filterEnty.subSysNr.trim().equals("")) && isValidAdlCriteriaString(filterEnty.subSysNr)) match {
              case true  => sb.append(msg)
              case false => {
                (filterEnty.suppNr != null && !(filterEnty.suppNr.trim().equals("")) && isValidAdlCriteriaString(filterEnty.suppNr)) match {
	              case true  => sb.append(msg)
	              case false => /* Do nothing */
                }
              }
            }
          }
        }
      }
    }
    
    sb
  } //end of isValidAdlFilterCriteria  

  /**
   * To check whether the given additional filter criteria is valid or not
   * for
   */
  def isEmptyOrdDelDay(filterEnty: OMFilterEntity): StringBuffer = {
    var sb = new StringBuffer()
    if (filterEnty.ordDay == null && filterEnty.delDayFrom == null && filterEnty.delDayUntil == null) {
     sb.append(ms.getKeyVal("omOrdDelMSg"))
    }
    sb
  } //end of isValidAdlFilterCriteria  

  /**
   * To check whether the given additional filter criteria is valid or not
   * for
   */
  def isAdlFilterCriteriaExists(filterEnty: StkOrdSelectedFilterEntity): Boolean = {
    var isExists = false
    if (filterEnty.sgNr != null && !(filterEnty.sgNr.trim().equals(""))) isExists = true
    if (filterEnty.artNr != null && !(filterEnty.artNr.trim().equals(""))) isExists = true
    if (filterEnty.subSysNr != null && !(filterEnty.subSysNr.trim().equals(""))) isExists = true
    if (filterEnty.artDesc != null && !(filterEnty.artDesc.trim().equals(""))) isExists = true
    if (filterEnty.remStkCriteria != null && !(filterEnty.remStkCriteria.trim().equals(""))) isExists = true
	if (filterEnty.merGroupId != null && !(filterEnty.merGroupId.trim().equals(""))) isExists = true
    /*Additional Filter check for Supplier number and Supplier name */
    if (filterEnty.suppNr != null && !(filterEnty.suppNr.trim().equals(""))) isExists = true
    if (filterEnty.suppName != null && !(filterEnty.suppName.trim().equals(""))) isExists = true

    isExists
  } //end of isValidCorrLeadtimeBBXDOrder

  /**
   * To check whether the given additional filter criteria is valid or not
   * for
   */
  def isValidSuppCriteria(filterEnty: StkOrdSelectedFilterEntity): StringBuffer = {
    var sb = new StringBuffer()
    if (filterEnty.suppName != null && !(filterEnty.suppName.trim().equals(""))) {
      val result = filterEnty.suppName.replace("%", "").trim()
      if (result.length() < 3) {
        sb.append(ms.getKeyVal("suppNameCheck"))
      }
    }
    sb
  } //end of isValidSuppCriteria  

  /**
   * To check whether the given Order Day  filter criteria is valid or not
   * for
   */
  def isValidOrdDay(filterEnty: OMFilterEntity): StringBuffer = {
    var sb = new StringBuffer()
    val dateFormat = DateUtil.dateFormat

    if (filterEnty.ordDay != null && filterEnty.delDayFrom != null) {
      if ((filterEnty.ordDay.after(filterEnty.delDayFrom)) && !(DateUtil.isSameDay(filterEnty.delDayFrom, filterEnty.ordDay))) {
        sb.append(ms.getKeyVal("ordDayRangeValidityCheck"))
      }
    } else if (filterEnty.ordDay != null && filterEnty.delDayUntil != null) {
      if ((filterEnty.ordDay.after(filterEnty.delDayUntil)) && !(DateUtil.isSameDay(filterEnty.delDayUntil, filterEnty.ordDay))) {
        sb.append(ms.getKeyVal("ordDayRangeValidityCheck"))
      }
    }
    sb
  } //end of isValidOrdDay  

  /**
   * To check whether the given  DelDayFrom filter criteria is valid or not
   * for
   */
  def isValidDelDayFrom(filterEnty: OMFilterEntity): StringBuffer = {
    var sb = new StringBuffer()
    if (filterEnty.delDayFrom == null) sb.append(ms.getKeyVal("delDayFromMandatoryCheck"))
    sb
  } //end of isValidDelDayFrom  	
  
  /**
   * For RU new, supplier is mandatory 
   */
  def isSupplierExists(filterEnty: OMFilterEntity): StringBuffer = {
    var sb = new StringBuffer()
    if (filterEnty.isNewDist && (filterEnty.supNo == null || filterEnty.supNo.trim.isEmpty())) sb.append(ms.getKeyVal("omRuNewSuppMandatory"))
    sb
  } //end of isValidDelDayFrom 

  /**
   * To check whether the given DelDayUntil filter criteria is valid or not
   * for
   */
  def isValidDelDayUntil(filterEnty: OMFilterEntity): StringBuffer = {
    var sb = new StringBuffer()
    val dateFormat = DateUtil.dateFormat

    if (filterEnty.delDayFrom == null && filterEnty.delDayUntil != null) {
      if ((filterEnty.delDayUntil.before(DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))))

        && !(DateUtil.isSameDay(filterEnty.delDayUntil, DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))))) {
        sb.append(ms.getKeyVal("delDayUntilValidityCheck"))
      }
    } else if (filterEnty.delDayUntil != null && filterEnty.delDayFrom != null) {

      if ((filterEnty.delDayFrom.after(filterEnty.delDayUntil))
        && !(DateUtil.isSameDay(filterEnty.delDayUntil, filterEnty.delDayFrom))) {
        sb.append(ms.getKeyVal("delDayRangeValidityCheck"))
      }
    }
    sb
  } //end of isValidDelDayUntil  
  
  
  /**
   * to check correctness of given supplier criteria
   */
  def isValidSupCriteria(fltrEnty: OMFilterEntity): StringBuffer = {
    var sb: StringBuffer = new StringBuffer()
    (fltrEnty.delDayFrom == null) match {
      case true => sb.append(ms.getKeyVal("delDayFromMandatoryCheck"))
      case _ => {
    if ((fltrEnty.supNo == null || fltrEnty.supNo.trim().equals(""))
      && (fltrEnty.supName == null || fltrEnty.supName.trim().equals(""))) {
      sb.append(ms.getKeyVal("noSupCriteria"))
        }
      }
    } 
    sb
  } //end of isValidSupCriteria
  
  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getOMUserRole(ms: OMScreen): Int = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = ms.getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN) || lbUsrRoles.contains(UserRole.SC) || lbUsrRoles.contains(UserRole.CM)) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)) {
        usrRole = UserRole.READ
      } else if (lbUsrRoles.contains(UserRole.STORE) || lbUsrRoles.contains(UserRole.STORE2)) {
        usrRole = UserRole.NOACCESS
      }
    } catch {
      case e: Throwable => log.error("getStkOrdUserRole operation is failed:" ,e)
    } finally { log.info("getStkOrdUserRole status:" + usrRole) }

    usrRole
  } //end of getStkOrdUserRole
  
  
  /**
   * Get the selected article list from art search dialog 
   */
  def isReadOnlyMode():Boolean = {
    var result = false
    val selOrdType = ms.getSelOrdType
    selOrdType match {
      case STOC_TYP_UI      => /* Do checks for STOC type, if required */
      case STOC_DIST_TYP_UI => /* Do checks for SD type, if required */
      case RUSH_TYP_UI      => /* Do checks for RU type, if required */
      case BBXD_TYP_UI      => {
        ms.isNewDist match {
          case false => {
            /* This is export mode, */
            val readLi = List(STATUS_NEW, STATUS_NOTIFIED, STATUS_ORDERED) 
            result = ms.xdArtPnl._masterList.filter(ele => readLi.contains(ele.ordStatus)).size == ms.xdArtPnl._masterList.size
          }
          case true => {/* This is new mode */}
        }//new mode check.
      }//end of sd type
      case _ => log.debug("Unsupported order type in isReadOnlyMode")
    }
    
    result
  }// isReadOnlyMode
  
  /** 
   * check user role is full access or read access, and is it history. 
   */
  def isFullAccess :Boolean = {
    var result = if (ms.OMUserRole == UserRole.FULLACCESS) true else false
    log.debug(" USER access rights result:" + result)
    val filterEnty = ms.getFilterEntity
    if(result && filterEnty != None) { result = !filterEnty.get.isHistoryDate; log.debug(" IsHistoryDate result:" + result) }
    if(result) { result = !isReadOnlyMode }
    
    log.debug(" IsReadOnlyMode result:" + result)
    result
  }
  
  /** 
   * Check the user whether he is having full access permission or not.. 
   */
  def isValidUser :Boolean = (ms.OMUserRole == UserRole.FULLACCESS)
  
  def getPuarAssortment(puar:Int, assrtdbList:List[AssortmentEntity], sessionAssort:String = ""):String = {
    var result = ""
    val assortList = assrtdbList.filter(elePuar => elePuar.puar == puar).map(_.assrtName)  
    assortList.nonEmpty match {
      case true  => {
        if (sessionAssort.nonEmpty && assortList.contains(sessionAssort)) result = sessionAssort
        else result = assortList.head
      }
      case false => /* Do nothing */
    }
    result   
  }
}//end class