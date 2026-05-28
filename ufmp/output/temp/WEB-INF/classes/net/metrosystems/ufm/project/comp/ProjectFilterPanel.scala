package net.metrosystems.ufm.project.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.ufm.project.ProjectScreen
import net.metrosystems.ufm.project.entity.ProjectSelFilterEntity
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink

class ProjectFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: ProjectScreen) extends MSFilterPanel(id, modal) {
  this.setOutputMarkupId(true)
  val dateFormat = RootApp.dateFormat

  /** Get the page parameters */

  val prmNew = inputParams.get("paramNew").toBoolean()
  val prmOpen = inputParams.get("paramOpen").toBoolean()
  val prmInWork = inputParams.get("paramInWork").toBoolean()
  val prmInPrep = inputParams.get("paramInPrep").toBoolean()
  val prmClosed = inputParams.get("paramClosed").toBoolean()
  val prmProName = inputParams.get("paramProName").toString()

  var pSelDay = inputParams.get("paramSelDay").toString()
  var prmSelDay = if (pSelDay != null && !pSelDay.equals("")) dateFormat.parse(pSelDay) else null

  var filterEnty = ProjectSelFilterEntity(prmNew, prmOpen, prmInWork, prmInPrep, prmClosed, prmSelDay, prmProName)

  /**
   * Create Form component and all other components
   * to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)
  
  val statusWmc = new WebMarkupContainer("statusWmc") 
  statusWmc.setOutputMarkupId(true)
  statusWmc.setOutputMarkupPlaceholderTag(true)
  form.add(statusWmc)

  var st_new = MSAjaxCheckBox("new", VarModel(filterEnty._new, filterEnty._new_=), (target: AjaxRequestTarget) => {})
  st_new.setOutputMarkupId(true)
  statusWmc.add(st_new)

  var open = MSAjaxCheckBox("open", VarModel(filterEnty.open, filterEnty.open_=), (target: AjaxRequestTarget) => {})
  open.setOutputMarkupId(true)
  statusWmc.add(open)

  val inWork = MSAjaxCheckBox("inWork", VarModel(filterEnty.inWork, filterEnty.inWork_=), (target: AjaxRequestTarget) => {})
  inWork.setOutputMarkupId(true)
  statusWmc.add(inWork)

  var inPrep = MSAjaxCheckBox("inPrep", VarModel(filterEnty.inPrep, filterEnty.inPrep_=), (target: AjaxRequestTarget) => {})
  inPrep.setOutputMarkupId(true)
  statusWmc.add(inPrep)

  var closed = MSAjaxCheckBox("closed", VarModel(filterEnty.closed, filterEnty.closed_=), (target: AjaxRequestTarget) => {})
  closed.setOutputMarkupId(true)
  statusWmc.add(closed)

  val selDay = new MSRichDateTextField("selDay", VarModel(filterEnty.selDay, filterEnty.selDay_=))
  selDay.setOutputMarkupId(true)
  form.add(selDay)
  selDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })

  var proName = MSRichGenTextField[String]("proName", VarModel(filterEnty.proName, filterEnty.proName_=), form)
  proName.setOutputMarkupId(true)

  /** To add the enter key behavior */
//  form.add(new RuturnBehavior(onExecute))
  form.add(KeyBehavior(13, onExecute))
  form.add(KeyBehavior(119, onExecute))


  var isFromOK = false

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      var sbRes = ms.validate.isValidFilterCriteria(filterEnty)
      if (sbRes == null) {
        isFromOK = true
        onExecute(target)
      } else {
        ms.showErrorMsg(sbRes.toString(), target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okSubmitLink)

  /** Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  form.add(lnk)

  /** onExecute called when F7 is pressed*/
  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    if (isFromOK)
      doOnExecute(target)
    else {
      var sbRes = ms.validate.isValidFilterCriteria(filterEnty)
      if (sbRes == null) doOnExecute(target)
      else { isFromOK = false; ms.showErrorMsg(sbRes.toString(), target) }
    }
  } //end of onExecute  

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    /** if F8 shall be limited to execute only when modal is shown ... */
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        if (true) {
          doRespond(target)
        } else {
          ms.showInfoMsg(ms.getKeyVal("incorrectSupName"), target)
        }
      } catch {
        case e:Throwable => log.error("Unable to set the selected values in filter:" ,e)
      } //end of try.
    } else {
      log.debug("called F8, but no modal.shown ...")
    } //end of model visibility check.
  } //end of doOnExecute

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    filterEnty = ms.tempFltrEnty
    target.add(ms.feedbackPanel)
    target.add(getPage())
    modal.close(target)
  } //end of onAbort

  def doRespond(target: AjaxRequestTarget) = {
    log.info("...called doRespond")
    var submitParameters: PageParameters = new PageParameters

    submitParameters.set("paramNew", filterEnty._new)
    submitParameters.set("paramOpen", filterEnty.open)
    submitParameters.set("paramInWork", filterEnty.inWork)
    submitParameters.set("paramInPrep", filterEnty.inPrep)
    submitParameters.set("paramClosed", filterEnty.closed)
    submitParameters.set("paramProName", if (filterEnty.proName == null) "" else filterEnty.proName)
    submitParameters.set("paramSelDay", if (filterEnty.selDay == null) "" else dateFormat format filterEnty.selDay toString)
    //To differentiate whether it is from main screen or from filter 
    if(!inputParams.get("isReprotScreen").isNull && !inputParams.get("isReprotScreen").isEmpty()) dosetSubmitParameters(submitParameters)
    submitParameters.set("isFromFilter", "true")
    log.info("submitparameter for project: " + submitParameters)
    /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
    //setResponsePage(classOf[ProjectScreen], submitParameters)
    ms.yellowPanel.isModalEnabled = false
    target.add(ms.getYellowPanel.modalpanel)
    val url = urlFor(classOf[ProjectScreen], submitParameters)
    target.appendJavaScript("window.location='" + url + "';")    

  }
   
  def dosetSubmitParameters(submitParameters: PageParameters):PageParameters={
    log.info("submitparameter for project is from Report screen ")
    submitParameters.set("isReprotScreen", "true")
    submitParameters.set("isReportFilter", "true")
   submitParameters 
  }

  override def onInitialize() {
    super.onInitialize()
    ms.tempFltrEnty = ProjectSelFilterEntity(prmNew, prmOpen, prmInWork, prmInPrep, prmClosed, prmSelDay, prmProName)
  } //end of onInitialize

  /**
   * Start Form processing via Ajax ... .
   * be sure that all FormComponents are already added to the form!!!
   */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
} // end of DSDOrdFilterPanel  class 
