package net.metrosystems.ufm.generalparameter.comp

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.ufm.generalparameter.entity.{InterfacesEntity,InterfacesTabGlue}
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import org.apache.wicket.ajax.form.AjaxFormChoiceComponentUpdatingBehavior

/**
 * InterfacesTabPanel Companion object
 */
object InterfacesTabPanel {
  def apply(id: String, loggedInUserId: String, isAdmin: Boolean, parent: GeneralParameter) = {
    new InterfacesTabPanel(id, loggedInUserId, isAdmin, parent)
  }
}

/**
 * InterfacesTabPanel Companion class, which holds all the components
 * related to InterfacesTab
 */
@serializable
class InterfacesTabPanel(id: String, loggedInUserId: String, isAdmin: Boolean, parent: GeneralParameter) extends Panel(id) with ButtonAction {
  /* Create the glue instance to interact with DB*/
  val ifsGlue = new InterfacesTabGlue()
 
   /* Interfaces model object */
  var ifsEntity = doInternationalization(getEntityData)

  log.debug("Initial data is loaded successfully")

  val InterfacesParamForm = new Form("InterfacesTabForm")
  this add (InterfacesParamForm)
  InterfacesParamForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  InterfacesParamForm.add(mainwmc)
  
  val ajaxFunctSetButtonPanel = (target: AjaxRequestTarget) => { parent.buttonPanel.setBtnEnabled(true, target) } 
  
  val cbMovieEnable = MSAjaxCheckBox("MovieEnable", VarModel(ifsEntity.MovieEnable, ifsEntity.MovieEnable_=),
    ajaxFunctSetButtonPanel, mainwmc)
    
      /**
   * Method to respond for button panel save.
   */
  override def onSaveClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in InterfacesTabPanel class")
    try {     
        val sbChangedAttr = ifsEntity.getChangedAttributeList(ifsEntity)
        /* Send to the DB to save attributes */
        log.debug("BEFORE SAVE " + ifsEntity)      
        if (ifsGlue.save(ifsEntity, sbChangedAttr)) {
          log.info("Save Interfaces done: " + ifsEntity)
          log.debug("After SAVE" + ifsEntity)
           parent.showInfo("saveInterfacesSuccess", target)
          parent.btnPanel.setBtnEnabled(false, target)
        } //save check.
               
    } catch {
      case e: Throwable => {
        log.error("Save Interfaces failed, reason:" , e)
        parent.showErrorMsg(parent.getKeyVal("saveInterfacesFailed") + ":" + e.getMessage(), target)
      }
    }
  } //end of save click
    
    /**
   * Method to respond for button panel cancel.
   */
  override def onCancelClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in InterfacesTabPanel class")
    try {
      val ifsEntityNew = getEntityData()
      updateModelValues(ifsEntityNew)
      target add mainwmc
      parent.showInfo("reloadInterfacesSuccess", target)
      parent.buttonPanel.setBtnEnabled(false, target)
    } catch {
      case e: Throwable => {
        log.error("Resetting Interfaces failed, reason:" , e)
      }
    }
  } //end of cancel click.  

  /* Set initial component status */
  if (isAdmin) setEnableComponents(true)
  else setEnableComponents(false)

  /**
   * Enable/Disable the components of steeringParamTabPanel components based on
   * edit check box selection
   */
  def setEnableComponents(isEnable: Boolean): Unit = {
    cbMovieEnable setEnabled isEnable
  } //end of setEnableComponents
    
     /**
   * To update the components based on the value object
   */
  def updateModelValues(newEntity: InterfacesEntity): Unit = {
     ifsEntity.MovieEnable_=(newEntity.MovieEnable)    
  } //end of updateModelValues

  /**
   * To get the data from DB
   */
  def getEntityData(): InterfacesEntity = {
    ifsGlue.loadInterfaces
  }
  
   /**
   * Do the required internationalization on an entity object
   */
  def doInternationalization(entity: InterfacesEntity): InterfacesEntity = {
    /* Do internationalization if required */
    entity
  }
  
  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
AjaxFormValidatingBehavior.addToAllFormComponents(InterfacesParamForm, "onchange");
  
}