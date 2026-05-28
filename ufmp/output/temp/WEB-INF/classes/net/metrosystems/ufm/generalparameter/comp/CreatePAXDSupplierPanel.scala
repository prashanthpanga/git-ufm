package net.metrosystems.ufm.generalparameter.comp

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

/**
 * This panel is to create a new cutoff time
 * User will give his input and on clicking a new cuttoff time will be added
 */
class CreatePAXDSupplierPanel(id: String, window: MSModalWindow,
  parent: PAXDSupplierTabPanel) extends MSFilterPanel(id, window) {
  val form = new Form("AddPAXDSupplierForm")
  add(form)

  //var paxdSupplier = MSRichGenTextField("paxdSuppNo", VarModel(parent.addPaxdSuppEntity.supplierNo, parent.addPaxdSuppEntity.supplierNo_=), classOf[Int])
  var paxdSupplier = MSRichGenTextField("paxdSuppNo", VarModel(parent.newPaxdSupp, parent.newPaxdSupp_=))
  paxdSupplier.setOutputMarkupId(true)
  paxdSupplier.add(new PatternValidator("[0-9,; ]+"))
  form.add(paxdSupplier)
  f7FocusComp = paxdSupplier
  
  /* If we use MSSubmitLink, the form is not submitting properly, so replaced with
	 * AjaxSubmitLink */
  var okSubmitLink = new MSSubmitLink("a", null) {
    override def onSubmit() { /* Nothing to do */ }
  }

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
    	onExecute(target) 
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okButton)

  def onExecute = (target: AjaxRequestTarget) => {
    try {
    	if(parent.addNewPAXDSupplier(target)) { 
    		target.add(getPage())
    		window.close(target)
    	}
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

  def onAbort = (target:AjaxRequestTarget) => {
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
  
 /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
}