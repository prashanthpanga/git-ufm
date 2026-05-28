package net.metrosystems.ufm.jobcontrol.comp
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.markup.html.form.Form
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.form.DropDownChoice
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.jobcontrol.entity.JobConfigEntity
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.link.MSSubmitLink
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import scala.collection.JavaConversions.bufferAsJavaList
import org.apache.wicket.validation.validator.StringValidator
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.ufm.jobcontrol.JobControlScreen


class CreateJobConfigPanel(id: String, window: MSModalWindow, parent: JobConfigPanel,mainPage: JobControlScreen, newConfigEntity: JobConfigEntity) extends MSFilterPanel(id, window) {

  val form = new Form("createJobConfigForm")
  
  form.setOutputMarkupId(true)
  add(form)
  
  /**
   * prepare the Textfield for
   * 1. ReportName
   * 2. Runtime
   */

  
  // creating models
  
  val reportNameListValues = new ListBuffer[String]()
  parent._mainPage.jobDefinitionGlue.loadJobDefinitions().foreach(e => reportNameListValues.append(e.reportName))
  var reportNameDropDown = new DropDownChoice("reportNameDropDown", VarModel(newConfigEntity.reportName, newConfigEntity.reportName_=), reportNameListValues)
  reportNameDropDown.setOutputMarkupId(true)
  reportNameDropDown.setNullValid(false)
  f7FocusComp = reportNameDropDown
  form.add(reportNameDropDown)

  
  var runtimeField = MSRichGenTextField("runtimeField", VarModel(newConfigEntity.runtime,   newConfigEntity.runtime_=))
  runtimeField.add(StringValidator.maximumLength(32))
  runtimeField.add(new RuntimeValidator)
//  runtimeField.setRequired(true)
  runtimeField.setOutputMarkupId(true)
  form.add(runtimeField)
 
  val mondayModel = VarModel(newConfigEntity.monday, newConfigEntity.monday_=)
  val tuesdayModel = VarModel(newConfigEntity.tuesday, newConfigEntity.tuesday_=)
  val wednesdayModel = VarModel(newConfigEntity.wednesday, newConfigEntity.wednesday_=)
  val thursdayModel = VarModel(newConfigEntity.thursday, newConfigEntity.thursday_=)
  val fridayModel = VarModel(newConfigEntity.friday, newConfigEntity.friday_=)
  val saturdayModel = VarModel(newConfigEntity.saturday, newConfigEntity.saturday_=)
  val sundayModel = VarModel(newConfigEntity.sunday, newConfigEntity.sunday_=)
  val emailToModel = VarModel(newConfigEntity.emailTo, newConfigEntity.emailTo_=)
  val emailCCModel = VarModel(newConfigEntity.emailCC, newConfigEntity.emailCC_=)
  val dataAsAttachmentModel = VarModel(newConfigEntity.dataAsAttachment, newConfigEntity.dataAsAttachment_=)
  val filenameModel = VarModel(newConfigEntity.filename, newConfigEntity.filename_=)

  val ajaxCheckBoxFunct = (target: AjaxRequestTarget)=>{}
  
  var mondayField = MSAjaxCheckBox("monday", mondayModel, ajaxCheckBoxFunct) 
  var tuesdayField = MSAjaxCheckBox("tuesday", tuesdayModel, ajaxCheckBoxFunct) 
  var wednesdayField = MSAjaxCheckBox("wednesday", wednesdayModel, ajaxCheckBoxFunct) 
  var thursdayField = MSAjaxCheckBox("thursday", thursdayModel, ajaxCheckBoxFunct) 
  var fridayField = MSAjaxCheckBox("friday", fridayModel, ajaxCheckBoxFunct) 
  var saturdayField = MSAjaxCheckBox("saturday", saturdayModel, ajaxCheckBoxFunct) 
  var sundayField = MSAjaxCheckBox("sunday", sundayModel, ajaxCheckBoxFunct) 
  var emailToField = MSRichGenTextField("emailTo", emailToModel) 
  var emailCCField = MSRichGenTextField("emailCC", emailCCModel) 
  var dataAsAttachmentField = MSAjaxCheckBox("dataAsAttachment", dataAsAttachmentModel, ajaxCheckBoxFunct) 
  var filenameField = MSRichGenTextField("filename", filenameModel) 

  form.add(mondayField)
  form.add(tuesdayField)
  form.add(wednesdayField)
  form.add(thursdayField)
  form.add(fridayField)
  form.add(saturdayField)
  form.add(sundayField)
  form.add(emailToField)
  form.add(emailCCField)
  form.add(dataAsAttachmentField)
  form.add(filenameField)

  
  f7FocusComp = runtimeField

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      val msgInfo = isValidFilterCriteria(newConfigEntity)
      if(msgInfo == null){
      parent._mainPage.jobConfigGlue.createNewJobConfig(newConfigEntity)
      parent._mainPage.onRefreshClick(target)
      window.close(target)
    }else{
      mainPage.showErrorMsg( msgInfo.toString(), target)
    }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okButton)

  def onExecute = (target: AjaxRequestTarget) => {
    try {
    } catch {
      case e: Throwable => ("",e)
    }
  }

  /**
   * To respond cancel button
   */
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form )

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    window.close(target)
  }

  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
      target.add(getPage())
      true
    }
  })

  /* Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!!*/
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
  
  
  def isValidFilterCriteria(jcEntity: JobConfigEntity): StringBuffer = {
    var sb: StringBuffer = null
    if (jcEntity._runtime == null || jcEntity._runtime == "") sb = new StringBuffer(mainPage.getKeyVal("runtimereq"))
    else sb = null
    sb
  }

}