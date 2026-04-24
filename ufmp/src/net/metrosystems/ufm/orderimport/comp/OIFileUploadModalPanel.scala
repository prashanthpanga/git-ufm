package net.metrosystems.ufm.orderimport.comp

import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.validation.validator.StringValidator
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.{ MSRichDateTextField, MSRichGenTextField }
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.pricemaintenance.entity.PMEntity
import net.metrosystems.ufm.pricemaintenance.entity.PMSelFilterEntity
import org.apache.wicket.request.mapper.parameter.PageParameters
import java.util.Date
import net.metrosystems.ufm.pricemaintenance.PMScreen
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.label.MSCurrencyLabel
import net.metrosystems.base.web.component.textfield.MSRichCurrTextField
import org.apache.wicket.markup.html.form.upload.FileUploadField
import org.apache.wicket.util.lang.Bytes
import net.metrosystems.ufm.orderimport.process.OIFileProcessor
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.ufm.orderimport.entity.OIFileUploadEntity
import net.metrosystems.ufm.orderimport.OIScreen
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootApp

/**
 * This panel is to upload a new import data
 */
class OIFileUploadModalPanel(id: String, window: MSModalWindow, ms: OIScreen) extends MSFilterPanel(id, window) {

  var isEnableOk = true
  val form = new Form("EditModalForm")
  form.setOutputMarkupId(true)
  add(form)

  var fileUploadField: FileUploadField = null
  var enableUpload = false
  var filterEnty = OIFileUploadEntity("")
  var fileUpd: org.apache.wicket.markup.html.form.upload.FileUpload = null

  //   /* Container to hold the button components for Upload Block */
  val fileUploadWmc = MSWebMarkupContainer("fileUploadWmc")(MSCompSettings(() => true, () => enableUpload))
  fileUploadWmc.setOutputMarkupId(true)
  fileUploadWmc.setOutputMarkupPlaceholderTag(true)
  form.add(fileUploadWmc)

  /**
   * To check whether the given filter criteria is valid or not.
   */
  def isValidFilterCriteria(target: AjaxRequestTarget): Boolean = {
    true
  } //end of doValidate

  val ajaxFctSubmitOk = { (target: AjaxRequestTarget) =>
    {
      try {
      if (isValidFilterCriteria(target)) {
        val fileUpload = fileUploadField.getFileUpload()
        (fileUpload != null) match {
          case true => {
            filterEnty.fileName_=(fileUpload.getClientFileName())
             //filterEnty.loggedInUserID_=(ms.getLoggedInUserID)
            /*prepend user as "FU" i.e File Upload */
            filterEnty.loggedInUserID_=(RootAppConstants.USER_FILE_UPLOAD+""+ms.getLoggedInUserID.substring(3, ms.getLoggedInUserID.length()))

            val fileProcess = new OIFileProcessor(fileUpload.getInputStream(), ms.getFilterEntity, ms)
            fileProcess.startFileProcess(filterEnty)
            enableUpload = false;
            target.add(fileUploadWmc)
          }
          case _ => log.info("File upload is null")
        }
      }
    }catch {
      case e:Exception  =>{
        log.error("file processing is failed:" ,e)
        throw e
      }
    }
    }
  }

  // Enable multipart mode (need for uploads file)
  form.setMultiPart(true)

  // max upload size, 10k
  form.setMaxSize(Bytes.kilobytes(8000))

  fileUploadField = new FileUploadField("fileUpload")
  form.add(fileUploadField)

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred**********") }

  val ajaxFctSubmitErr = { (target: AjaxRequestTarget, form: Form[_]) => log.debug("OI UploadFile - Submit Error") }
  var okUploadLink = MSAjaxSubmitLink("ok", form, ajaxFuncSubmitOk, ajaxFctSubmitErr, form)(MSCompSettings(() => enableUpload, () => true))
  fileUploadWmc.add(okUploadLink)
  var okUploadDisable = MSAjaxLink("okDisable", doDisableFunc, doErrorFunc, fileUploadWmc)(MSCompSettings(() => !enableUpload, () => true))

  fileUploadField.add(new AjaxEventBehavior("onChange") {
    @Override
    def onEvent(target: AjaxRequestTarget): Unit = {
      enableUpload = true; target.add(fileUploadWmc)
    }
  }) 
  
  val osDeliveryDayCheck = MSCheckBox("osDeliveryDayCheck", VarModel(filterEnty.osDelDayCheck, filterEnty.osDelDayCheck_=), form)(MSCompSettings(() => true, () => true))
  val priceSupressCheck = MSCheckBox("priceSupressCheck", VarModel(filterEnty.priceCheck, filterEnty.priceCheck_=), form)(MSCompSettings(() => true, () => true))
  if(RootApp.isSupressPrice.equalsIgnoreCase("J")){filterEnty.priceCheck_=(true)}
  
priceSupressCheck.add(new AjaxFormComponentUpdatingBehavior("change") {
  override def onUpdate(target: AjaxRequestTarget): Unit = {
    if (filterEnty.priceCheck) {
      log.info("It is checked → filterEnty.priceCheck = true")
    } else {
      filterEnty.priceCheck_=(false)
      log.info("It is unchecked → filterEnty.priceCheck = false")
    }
  }
})
  
  /**
   * To respond OK button
   */
  def ajaxFuncSubmitOk = (target: AjaxRequestTarget, form: Form[_]) => {
    onExecute(target)
  }

  def onExecute = (target: AjaxRequestTarget) => {
    try {
      ajaxFctSubmitOk(target)
      window.close(target)
      try {
        log.debug("submitparameter for OM: " + ms.loadPageParams)
        setResponsePage(classOf[OIScreen], ms.loadPageParams) 
      } catch {
        case e:Throwable => log.error("Unable to set the selected values in filter:" ,e)
      }//end of try.
    } catch {
      case e: Throwable => {("",e)
        window.close(target)
        ms.buttonPanel.operation.doRefresh(target)
        ms.showErrorMsg(ms.getKeyVal("wrongFormatData"), target)
      }
    }
  } //end of onExecute

  /**
   * To respond cancel button
   */
  form.add(MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => { onAbort(target) },
    (target: AjaxRequestTarget) => { onAbort(target) }))

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    ms.removeMsg(target)
    window.close(target)
  }

  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
      ms.removeMsg(target)
      true
    }
  })

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");

  override def onInitialize() {
    super.onInitialize()
  } //end of onInitialize

}// end of PMEditModalPanel  class 