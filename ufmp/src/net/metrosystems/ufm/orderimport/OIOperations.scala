package net.metrosystems.ufm.orderimport 

import scala.annotation.serializable
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import net.metrosystems.ufm.ordermaintenance.stocord.comp.OMSOPanel
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.suppliercommunication.SCScreen
import net.metrosystems.base.util.DateUtil.{getLogTime, getLogDuration}
import net.metrosystems.ufm.orderimport.comp.OIFileUploadModalPanel

/**
 * Util class which are executed for order type 'STOC'
 */
@serializable
class OIOperations(ms: OIScreen) {
  
  /* Do all the operations here */
  
  /**
   * Method to respond for button panel save.
   */
  def doRefresh(target: AjaxRequestTarget) {
    log.debug("OI doRefresh is triggered:")
    try {
      ms.removeMsg(target)
      /* Reload the values from the data base, and refresh 
       * the target by giving the main container */ 
      ms.oiPanel.masterList.clear();  
      ms.oiPanel.masterList.appendAll(ms.oiPanel.getEntityData.sortWith(_.execId > _.execId))
      if (ms.oiPanel.masterList.size > 0) { ms.setVisibilityStatus(false)         
      } else { ms.setVisibilityStatus(true) } 
      target.add(ms.oiPanel.mainwmc)
    } catch {
      case e: Exception => {
        log.error("OSG refresh failed, reason:" ,e)
        ms.showErrorMsg(ms.getKeyVal("reloadOSGroupIsFailed") + ":" + e.getMessage(), target)
      }
    } //end of try    
  } //end of save click

  
   /** Responds to the select Option in button action */
  def doFileUpload(target: AjaxRequestTarget): Unit = {
    log.debug("doEditProject() called......")
 //   ms.removeMsg(target)
      try {
            log.info("Start: doFileUpload  clicked"); val startTime = getLogTime
        val result = ms.openFileUploadModel(target)
          log.info("End: Project doFileUpload  clicked" + getLogDuration(startTime))
      } catch {
        case e: Exception => {
          log.error(" doFileUpload() failed " ,e)
          ms.showErrorMsg("doFileUpload Operation Aborted " + e, target)
        }
      }
  } //end of doFileUpload
  
}//end class