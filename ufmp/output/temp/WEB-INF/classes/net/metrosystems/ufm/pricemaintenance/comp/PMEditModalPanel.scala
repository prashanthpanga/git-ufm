package net.metrosystems.ufm.pricemaintenance.comp

import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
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
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

/**
 * This panel is to create a new cutoff time
 * User will give his input and on clicking a new cuttoff time will be added
 */
class PMEditModalPanel(id: String, window: MSModalWindow, var modalEnty: PMEntity, parent: PMPanel, ms: PMScreen) extends MSFilterPanel(id, window) {
  var isEnableOk = true
  val form = new Form("EditModalForm")
  add(form)

  val editBUBP = MSRichCurrTextField("editBUBP", VarModel(modalEnty.bubp, modalEnty.bubp_=))
  editBUBP.setEnabled(true)
  editBUBP.setOutputMarkupId(true)
  form.add(editBUBP)

  val validFrom = new MSRichDateTextField("validFrom", VarModel(modalEnty.validFrom, modalEnty.validFrom_=))
  validFrom.setEnabled(true)
  validFrom.setOutputMarkupId(true)
  form.add(validFrom)

  val validTill = new MSRichDateTextField("validTill", VarModel(modalEnty.validTo, modalEnty.validTo_=))
  validTill.setOutputMarkupId(true)
  form.add(validTill)
  f7FocusComp = validTill

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      isEnableOk = false
      onExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okButton)

  def onExecute = (target: AjaxRequestTarget) => {
    try {
      val sbRes = parent.validate.isValidEditCriteria(modalEnty)
      var callUpdateOnly = false
      if (sbRes == null) {
        if (DateUtil.isSameDay(parent.oldValidFrom, DateUtil.toSqlDate(modalEnty.validFrom)) && DateUtil.isSameDay(parent.oldValidTo, DateUtil.toSqlDate(modalEnty.validTo))) callUpdateOnly = true
        parent.editSelPmEnty(target, modalEnty, callUpdateOnly)
        log.info("Submit parameters in Edit PM panle ,art: " + modalEnty.artNr + " Price:" + modalEnty.bubp + " Valid From :" + modalEnty.validFrom + " Valid To :" + modalEnty.validTo)
        window.close(target)
      } else
        parent.getMainPage.showErrorMsg(sbRes.toString(), target)
    } catch {
      case e: Throwable => log.error("",e)
    }
  } //end of onExecute

  /**
   * To respond cancel button
   */
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form ) 

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
      ms.removeMsg(target)
      modalEnty.bubp=ms.tempModalFltrEnty.bubp
      modalEnty.validFrom=ms.tempModalFltrEnty.validFrom
      modalEnty.validTo=ms.tempModalFltrEnty.validTo
      // target.add(getPage())
      window.close(target)
  }
  
  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
      ms.removeMsg(target)
      modalEnty.bubp=ms.tempModalFltrEnty.bubp
      modalEnty.validFrom=ms.tempModalFltrEnty.validFrom
      modalEnty.validTo=ms.tempModalFltrEnty.validTo
     // target.add(getPage())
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
    ms.tempModalFltrEnty = PMEntity(modalEnty.artNr, modalEnty.artDesc, modalEnty.varNr, modalEnty.varDesc,modalEnty.gebiNr, modalEnty.supNo, modalEnty.supName, modalEnty.bubp, modalEnty.validFrom, modalEnty.validTo)
  } //end of onInitialize

}// end of PMEditModalPanel  class 