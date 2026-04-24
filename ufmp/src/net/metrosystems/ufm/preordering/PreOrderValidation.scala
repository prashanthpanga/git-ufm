package net.metrosystems.ufm.preordering

import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.project.entity.ProjectSelFilterEntity
import net.metrosystems.ufm.project.entity.ProjectEntity
import java.util.Date
import scala.collection.mutable.HashMap
import org.apache.wicket.ajax.AjaxRequestTarget
import java.text.SimpleDateFormat
import java.sql.ResultSet
import java.sql.SQLException
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.generalparameter.entity.PurchaseAreaTabGlue
import java.sql.PreparedStatement
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.preordering.entity.PreOrderGlue
import net.metrosystems.ufm.preordering.entity.PreOrderEntity
import net.metrosystems.ufm.preordering.entity.PreOrderSelFilterEntity

@serializable
class PreOrderValidation(parent: PreOrderingScreen) {

  /**
   * To check before save a project ADD/EDIT/Change Period operations
   */
  def checkBeforeSave(modalEnty: PreOrderEntity, target: AjaxRequestTarget): Boolean = {
    var isSave = true
 
    if (modalEnty.store_sales_from == null || modalEnty.store_sales_from.equals("")) {
      parent.showErrorMsg(parent.getKeyVal("preSalesFromMand"), target)
      isSave = false
    } else if (modalEnty.store_sales_to == null || modalEnty.store_sales_to.equals("")) {
      parent.showErrorMsg(parent.getKeyVal("preSalesToMand"), target)
      isSave = false
    } else if (modalEnty.store_capure_from == null || modalEnty.store_capure_from.equals("")) {
      parent.showErrorMsg(parent.getKeyVal("preStoreFromMand"), target)
      isSave = false
    } else if (modalEnty.store_capture_to == null || modalEnty.store_capture_to.equals("")) {
      parent.showErrorMsg(parent.getKeyVal("preStoreToMand"), target)
      isSave = false
    }  else  if (modalEnty.sales_desc == null || modalEnty.sales_desc.equals("")) {
      parent.showErrorMsg(parent.getKeyVal("ArtDescMissing"), target)
      isSave = false
    } else if (!modalEnty.sales_desc.matches("^[^']*$")) {
      parent.showErrorMsg(parent.getKeyVal("ArtDescInvalidChars"), target);
      isSave = false
    } else  if(modalEnty.cot == null || (modalEnty.cot.trim().equals(""))){
      modalEnty.cot="23:59"      
    } 
    
    else if (isValidTime(modalEnty.cot).length() < 0) {
      parent.showErrorMsg(parent.getKeyVal("cotmessage"), target); isSave = false
    } else if (!isExisits(modalEnty)) {

      val msg = parent.getKeyVal("ProjectExists") + (if (modalEnty.preOrderId == 0) "" else modalEnty.preOrderId)

      parent.showErrorMsg(msg, target)
      isSave = false
    }

    //escape single quotes prevent SQL issues ...
    /*if (modalEnty.sales_desc != null) {
    modalEnty.sales_desc = modalEnty.sales_desc.replace("'", "");
    }*/

    isSave
  }

  def isValidPuarCriteria(fltrEnty: PreOrderSelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if ((fltrEnty.puar == 0)) {
      sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    } else sb = null
    sb
  } //end of isValidPuarCriteria

  def isExisits(modalEnty: PreOrderEntity): Boolean = {

    val projList = parent.getpreOrdertGlue.getAllProjects().filter { ele => ele.preOrderId != modalEnty.preOrderId }
    var isSave = projList.filter { ele =>
      ele.sales_desc == modalEnty.sales_desc &&
        DateUtil.isSameDay(ele.store_sales_from, modalEnty.store_sales_from) && DateUtil.isSameDay(ele.store_sales_to, modalEnty.store_sales_to) && DateUtil.isSameDay(ele.store_capure_from, modalEnty.store_capure_from) &&
        DateUtil.isSameDay(ele.store_capture_to, modalEnty.store_capture_to)

    }.isEmpty
    isSave
  }
  /**
   * To validate the given time by taking the given time string
   */
  def isValidTime(time: String): StringBuffer = {
    log.debug("..........." + time)
    var sb = new StringBuffer()
    val msg = parent.getKeyVal("validTimeFormat")

    (time != null && !(time.trim().equals(""))) match {
      case true => {
        if (!time.contains(":")) {
          sb.append(msg)
        } else {
          val arrStr = time.split(":")
          for (ele <- arrStr) {
            if (ele.length() != 2) { sb.append(msg) }
            else {
              try { ele.toInt } catch { case e: Throwable => { sb.append(msg) } }
            }
          } //end of for
        }

        (sb.length() == 0) match {
          case true => {
            try {
              val arrStr = time.split(":")
              val hrs = arrStr(0).toInt; val min = arrStr(1).toInt
              if (hrs < 0 || hrs > 23) sb.append(msg)
              else if (min < 0 || min > 59) sb.append(msg)
            } catch { case e: Throwable => { sb.append(msg) } }
          }
          case false => /* Do nothing */
        } //end of length check.
      }
      case false => sb.append(msg) /* Do nothing */
    }
    sb
  } //end of isValidTime

  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getProjectUserRole: Int = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = parent.getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN) || lbUsrRoles.contains(UserRole.SC) || lbUsrRoles.contains(UserRole.CM)) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)) {
        usrRole = UserRole.READ
      } else {
        usrRole = UserRole.NOACCESS
      }
    } catch {
      case e: Throwable => log.error("getProjectUserRole operation is failed:", e)
    } finally { log.info("getProjectUserRole status:" + usrRole) }

    usrRole
  } //end of getProjectUserRole
}