package net.metrosystems.ufm.projectarticle

import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import java.util.Date
import scala.collection.mutable.HashMap
import org.apache.wicket.ajax.AjaxRequestTarget
import java.util.regex.Pattern
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.projectarticle.entity.ProjectArtEntity
import net.metrosystems.ufm.projectarticle.entity.ProjectArtSelFilterEntity
import net.metrosystems.ufm.projectarticle.entity.ProjectArtSelFilterEntity
import net.metrosystems.base.util.StateChangeType

@serializable
class ProjectArtValidation(parent: ProjectArtScreen) {

  /**
   * To check whether the given filter criteria is valid or not
   */
  def isValidFilterCriteria(fltrEnty: ProjectArtSelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    val artpattern = Pattern.compile("[<;>;%]?=?[\\d+\\;+\\,+\\' '?]+%?")
    if ((fltrEnty.puar == 0 || fltrEnty.puar.toString().trim().equals(""))){
      sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    }else if (fltrEnty.proNameWthStatus == null || fltrEnty.proNameWthStatus.trim.equals("")) {
      sb = new StringBuffer(parent.getKeyVal("noAssortSelected"))
    } else if (fltrEnty.sgNr != null && !fltrEnty.sgNr.equalsIgnoreCase("") && artpattern.matcher(fltrEnty.sgNr.toString()).matches() == false) {
      sb = new StringBuffer(parent.getKeyVal("aaSgNoCriteria"))
    } else if (fltrEnty.artNos != null && !fltrEnty.artNos.equalsIgnoreCase("") && artpattern.matcher(fltrEnty.artNos.trim()).matches() == false) {
      sb = new StringBuffer(parent.getKeyVal("aaArtCriteria"))
    }
    sb
  }

  /**
   * To check whether the save operation is valid or not
   */
  def isValidSave(artLstToSave: ListBuffer[ProjectArtEntity]) = {
    var sb: StringBuffer = null
    var isValid = true
    var isSLChked = true
    
    if (!isValid) {
      sb = new StringBuffer(parent.getKeyVal("palFactMustNumber"))
    } else if (!isSLChked) {
      sb = new StringBuffer(parent.getKeyVal("SLShoulCheck"))
    }         
    if (artLstToSave.filter(_.changeType == StateChangeType.ADD).size >0 && RootApp.maxProjectSize < parent.getProjectArtGlue.getProArticlesCount + artLstToSave.filter(_.changeType == StateChangeType.ADD).size) {
      sb = new StringBuffer(parent.getKeyVal("maxProSizeReached"))
    }
    sb
  }

  /**
   * To generate messages based on key-Value pairs.
   */
  def generateMsg(mesgParams: ListBuffer[HashMap[String, String]], key: String, target: AjaxRequestTarget) {
    var count = 0
    key match {
      case "COMMON_DELETEMesg_KEY" => mesgParams.foreach(param => {
        if (count < 10) {

          if (param.keySet.contains("ordNums")) parent.showInfoMsg(parent.getKeyValue("proArtStockExists", param), target)
          else if (param.keySet.contains("delPreOrds")) parent.showInfoMsg(parent.getKeyValue("proArtDelPreDelPreOrds", param), target)
          else parent.showInfoMsg(parent.getKeyValue("proArt_deleted", param), target); count += 1
        }
      })
      case "COMMON_EXPORT_KEY" => mesgParams.foreach(param => { 
        if (count < 10) {
          if (param.keySet.contains("msg_Info")) parent.showInfoMsg(parent.getKeyValue("cb_failed", param), target)
          else parent.showInfoMsg(parent.getKeyValue("paramter_message", param), target); count += 1
        }
      })
      case "COMMON_SAVE_KEY" => mesgParams.foreach(param => {
        if (count < 10) {
          if (param.keySet.contains("preOrdDate")) parent.showInfoMsg(parent.getKeyValue("preOrd4ProArtSl", param), target)
          else if (param.keySet.contains("artExistsInOtherPro")) parent.showInfoMsg(parent.getKeyValue("proArtExNotValid", param), target)
          else if (param.keySet.contains("validFrom")) parent.showInfoMsg(parent.getKeyValue("OSGap4PrArt", param), target)
          else if (param.keySet.contains("MaxProSize")) parent.showInfoMsg(parent.getKeyValue("maxProSizeReached", param), target)
          else if (param.keySet.contains("artEx")) parent.showInfoMsg(parent.getKeyValue("artExMesg", param), target)          
          else parent.showInfoMsg(parent.getKeyValue("noOS4ProArt", param), target); count += 1
        }
      })
      case _ => mesgParams.foreach(param => { if (count < 10) { parent.showInfoMsg(parent.getKeyValue(key, param), target); count += 1 } })
    }

  }

  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getProjectArtUserRole: Int = {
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
      case e: Throwable => log.error("getProjectUserRole operation is failed:" ,e)
    } finally { log.info("getProjectUserRole status:" + usrRole) }

    usrRole
  } //end of getProjectUserRole

}//end class