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
import net.metrosystems.ufm.generalparameter.entity.{OrderSchemaGlue, PurchaseAreaTabGlue, SteeringParamEntity, SteeringParamTabGlue}
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import org.apache.wicket.ajax.form.AjaxFormChoiceComponentUpdatingBehavior

/**
 * SteeringParamTabPanel Companion object
 */
object SteeringParamTabPanel {
  def apply(id: String, loggedInUserId: String, isAdmin: Boolean, parent: GeneralParameter) = {
    new SteeringParamTabPanel(id, loggedInUserId, isAdmin, parent)
  }
}

/**
 * SteeringParamTabPanel Companion class, which holds all the components
 * related to SteeringParameters
 */
@serializable
class SteeringParamTabPanel(id: String, loggedInUserId: String, isAdmin: Boolean, parent: GeneralParameter) extends Panel(id) with ButtonAction {
  /* Create the glue instance to interact with DB*/
  val validate = new Validate(parent)
  val stpGlue = new SteeringParamTabGlue()
  val osGlue = new OrderSchemaGlue()
  val puarGlue = new PurchaseAreaTabGlue(loggedInUserId)


  /* SteeringParameter model object */
  var stpEntity = doInternationalization(getEntityData)

  var dbStpEntity = deepCopy(stpEntity)

  log.debug("Initial data is loaded successfully")

  val steeringParamForm = new Form("SteeringParamTabForm")
  this add (steeringParamForm)
  steeringParamForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  steeringParamForm.add(mainwmc)

  val artwmc = new WebMarkupContainer("artlevelwmc")
  artwmc.setOutputMarkupId(true)
  mainwmc.add(artwmc)

  val dcwmc = new WebMarkupContainer("dclevelwmc")
  dcwmc.setOutputMarkupId(true)
  mainwmc.add(dcwmc)

  val ajaxFunctSetButtonPanel = (target: AjaxRequestTarget) => { parent.buttonPanel.setBtnEnabled(true, target) } 

  val cbSatIsOrderDay = MSAjaxCheckBox("SaturdayIsOrderDay", VarModel(stpEntity.satIsOrderDay, stpEntity.satIsOrderDay_=),
    ajaxFunctSetButtonPanel, mainwmc)
  val cbSatIsDeliveryDay = MSAjaxCheckBox("SaturdayIsDeliveryDay", VarModel(stpEntity.satIsDeliveryDay, stpEntity.satIsDeliveryDay_=),
    ajaxFunctSetButtonPanel, mainwmc)
  val cbSunIsOrderDay = MSAjaxCheckBox("SundayIsOrderDay", VarModel(stpEntity.sunIsOrderDay, stpEntity.sunIsOrderDay_=),
    ajaxFunctSetButtonPanel, mainwmc)
  val cbSunIsDeliveryDay = MSAjaxCheckBox("SundayIsDeliveryDay", VarModel(stpEntity.sunIsDeliveryDay, stpEntity.sunIsDeliveryDay_=),
    ajaxFunctSetButtonPanel, mainwmc)
 
  val cbSatIsHolidayShift = MSAjaxCheckBox("SaturdayIsHolidayShift", VarModel(stpEntity.satIsHolidayShift, stpEntity.satIsHolidayShift_=),
    ajaxFunctSetButtonPanel, mainwmc)
  // CONSIDER_SATURDAY_FOR_OPL_SHIFTING functionality: demand is not realizing with R161000 .In future if this requirement is requested need to visible and remaining functionality will work
  // cbSatIsHolidayShift.setVisibilityAllowed(false) 

  
  var group = MSAjaxRadioGroup("group", VarModel(stpEntity.comsorder, stpEntity.comsorder_=),
    { (target: AjaxRequestTarget) => { parent.buttonPanel.setBtnEnabled(true, target) }

    }, mainwmc);

  group.add(new AjaxFormChoiceComponentUpdatingBehavior() {

    def onUpdate(target: AjaxRequestTarget): Unit =

      {
        parent.buttonPanel.setBtnEnabled(true, target)
        log.debug("Selected COMS order number is " + stpEntity.comsorder)
      }

  });

  MSAjaxRadioButton("3", VarModel(3), ajaxFunctSetButtonPanel, group)
  MSAjaxRadioButton("5", VarModel(5), ajaxFunctSetButtonPanel, group)
  MSAjaxRadioButton("7", VarModel(7), ajaxFunctSetButtonPanel, group)

  group.setRenderBodyOnly(false)
  group.setOutputMarkupId(true)  
  mainwmc.add(group);
  /*   1EGT 94312 :Removed from 12.2.400
  val cbSubSysArtNo = MSAjaxCheckBox("SubSysArtNo", VarModel(stpEntity.subsysArtNo, stpEntity.subsysArtNo_=),
    ajaxFunctSetButtonPanel, mainwmc)
  */  
    
  val cbEDIForDSD = MSAjaxCheckBox("EDIForDSD", VarModel(stpEntity.ediForDSD, stpEntity.ediForDSD_=),
    ajaxFunctSetButtonPanel, mainwmc)
    
  val cbNoDeliveryOnHoliday99 = MSAjaxCheckBox("noDeliveryOnHoliday99", VarModel(stpEntity.noDeliveryOnHoliday99, stpEntity.noDeliveryOnHoliday99_=),
    ajaxFunctSetButtonPanel, mainwmc)

  val cbNoDeliveryOnHoliday = MSAjaxCheckBox("noDeliveryOnHoliday", VarModel(stpEntity.noDeliveryOnHoliday, stpEntity.noDeliveryOnHoliday_=),
    ajaxFunctSetButtonPanel, mainwmc)

  val cbDispoDayHoliday99 = MSAjaxCheckBox("DispoDayHoliday99", VarModel(stpEntity.DispoDayHoliday99, stpEntity.DispoDayHoliday99_=),
    ajaxFunctSetButtonPanel, mainwmc)
    
  val ajaxFunctArtLevelCheckbox = (target: AjaxRequestTarget) => {
    /* To enable the buttons */
    parent.buttonPanel.setBtnEnabled(true, target)

    /* If articlelevel is deselected and dclevel is already selected, 
	    	  * deselect dclevel programatically */
    if (!stpEntity.isArtLevelSelected() && stpEntity.isDCLevelSelected()) {
      stpEntity.dcLevel = false
      target.add(dcwmc)
    }
  }
  val cbArticleLevel = MSAjaxCheckBox("ArticleLevel", VarModel(stpEntity.articleLevel, stpEntity.articleLevel_=),
    ajaxFunctArtLevelCheckbox, artwmc)

  val ajaxFunctDCLevelCheckbox = (target: AjaxRequestTarget) => {
    parent.buttonPanel.setBtnEnabled(true, target)
    /* If dclevel is selected and articlelevel is not selected, 
	    	  * select the article level programatically */
    if (stpEntity.isDCLevelSelected() && !stpEntity.isArtLevelSelected()) {
      stpEntity.articleLevel = true
      target.add(artwmc)
    }
  }
  val cbDCLevel = MSAjaxCheckBox("DCLevel", VarModel(stpEntity.dcLevel, stpEntity.dcLevel_=),
    ajaxFunctDCLevelCheckbox, dcwmc)   
  /**
   * Method to respond for button panel save.
   */
  override def onSaveClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in ST Pram class")
    try {     
      if (doValidate(target)) {
        val sbChangedAttr = stpEntity.getChangedAttributeList(dbStpEntity)
        /* Send to the DB to save attributes */
        log.debug("BEFORE SAVE" + stpEntity)      
        if (stpGlue.save(stpEntity, sbChangedAttr)) {
          log.info("Save steering parameters done: " + stpEntity)
          log.debug("After SAVE" + stpEntity)
           parent.showInfo("saveSTParamsSuccess", target)
          parent.btnPanel.setBtnEnabled(false, target)

          /* To do the OrderSchema export */
          if (stpEntity.isOrderSchemeExportRequired(sbChangedAttr)) {
            parent.showInfo("osExportIsTriggered", target)
            if (osGlue.doOrderSchemeExport) parent.showInfo("osExportSuccess", target)
            else parent.showError("osExportFailed", target)
          }
        } else {
          parent.showError("saveSTParamsFailed", target)
        } //save check.
      } //do validation					
    } catch {
      case e: Throwable => {
        log.error("Save steering parameters/Orderschema Export failed, reason:" , e)
        parent.showErrorMsg(parent.getKeyVal("saveSTParamsFailed") + ":" + e.getMessage(), target)
      }
    }
  } //end of save click

  /**
   * To validate the SteeringParams.
   * @return true if valid, false otherwise
   */
  def doValidate(target: AjaxRequestTarget): Boolean = {
    var isValid = true

    /* Check de-selection of sat day */
    var sb1 = validate.checkOrderdaySaturdayValue(stpEntity, dbStpEntity)
    if (sb1.length() > 0) {
      parent.showErrorMsg(sb1.toString(), target)
      isValid = false
    }

    /* Check de-selection of sun day */
    var sb2 = validate.checkOrderdaySundayValue(stpEntity, dbStpEntity)
    if (sb2.length() > 0) {
      parent.showErrorMsg(sb2.toString(), target)
      isValid = false
    }

    /* Check if both article and dclevels are deseleted */
    var sb3 = validate.chekArtAndDCLevelSelection(stpEntity, puarGlue)
    if (sb3.length() > 0) {
      parent.showErrorMsg(sb3.toString(), target)
      isValid = false
    }

    isValid
  } //end of validation.
  /**
   * Method to respond for button panel cancel.
   */
  override def onCancelClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in ST Pram class")
    try {
      val stpEntityNew = getEntityData()
      updateModelValues(stpEntityNew)
      target add mainwmc
      parent.showInfo("reloadSTParamsSuccess", target)
      parent.buttonPanel.setBtnEnabled(false, target)
    } catch {
      case e: Throwable => {
        log.error("Restting steering parameters failed, reason:" , e)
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
    cbSatIsOrderDay setEnabled isEnable
    cbSatIsDeliveryDay setEnabled isEnable
    cbEDIForDSD setEnabled isEnable
    cbSunIsOrderDay setEnabled isEnable
    cbSunIsDeliveryDay setEnabled isEnable
    cbNoDeliveryOnHoliday99 setEnabled isEnable
    cbDispoDayHoliday99 setEnabled isEnable
    cbSatIsHolidayShift setEnabled isEnable
    group setEnabled isEnable
    /*cbSubSysArtNo setEnabled isEnable*/  //1EGT 94312 :Removed from 12.2.400
    cbArticleLevel setEnabled isEnable
    cbDCLevel setEnabled isEnable

    /* EDI export is enabled only when EDI_EXPORT_ALLOW is true in c02_parameters */
    if (isEnable) cbEDIForDSD setEnabled parent.ediExportAllow
  } //end of setEnableComponents

  /**
   * To update the components based on the value object
   */
  def updateModelValues(newEntity: SteeringParamEntity): Unit = {
    stpEntity.satIsOrderDay_=(newEntity.satIsOrderDay)
    stpEntity.satIsDeliveryDay_=(newEntity.satIsDeliveryDay)
    stpEntity.ediForDSD_=(newEntity.ediForDSD)
    stpEntity.sunIsOrderDay_=(newEntity.sunIsOrderDay)
    stpEntity.sunIsDeliveryDay_=(newEntity.sunIsDeliveryDay)
    stpEntity.subsysArtNo_=(newEntity.subsysArtNo)
    stpEntity.articleLevel_=(newEntity.articleLevel)
    stpEntity.dcLevel_=(newEntity.dcLevel)
    stpEntity.noDeliveryOnHoliday99_=(newEntity.noDeliveryOnHoliday99)
    stpEntity.noDeliveryOnHoliday_=(newEntity.noDeliveryOnHoliday)
    stpEntity.DispoDayHoliday99_=(newEntity.DispoDayHoliday99)
    stpEntity.satIsHolidayShift_=(newEntity.satIsHolidayShift)
    stpEntity.comsorder_=(newEntity.comsorder)
    
  } //end of updateModelValues

  /**
   * To get the data from DB
   */
  def getEntityData(): SteeringParamEntity = {
    stpGlue.loadSteeringParam
  }

  /**
   * Do the required internationalization on an entity object
   */
  def doInternationalization(entity: SteeringParamEntity): SteeringParamEntity = {
    /* Do internationalization if required */
    entity
  }

  /** To get the deep copy of a given object */
  def deepCopy[A](a: A)(implicit m: reflect.Manifest[A]): A = util.Marshal.load[A](util.Marshal.dump(a))

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
AjaxFormValidatingBehavior.addToAllFormComponents(steeringParamForm, "onchange");
}//end of SteeringParamTabPanel