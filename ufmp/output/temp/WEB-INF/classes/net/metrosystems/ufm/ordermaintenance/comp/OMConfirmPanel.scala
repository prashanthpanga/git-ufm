package net.metrosystems.ufm.ordermaintenance.comp

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.ufm.ordermaintenance.xdock.OMXDButtonPanel
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

/**
 * This panel is to create a new cutoff time
 * User will give his input and on clicking a new cuttoff time will be added
 */
class OMConfirmPanel(id: String, window: MSModalWindow, parent: OMXDButtonPanel, mode:String) extends MSFilterPanel(id, window) {
  var isEnableOk = true
  val form = new Form("AddGroupForm")
  add(form)
  
  /* If we use MSSubmitLink, the form is not submitting properly, so replaced with
	 * AjaxSubmitLink */
  var okSubmitLink = new MSSubmitLink("a", null) {
    override def onSubmit() { /* Nothing to do */ }
  }

  /**
   * To respond yes button
   */
  var yesButton = MSAjaxSubmitLink("yes", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.info("User confirmed the split order")
      parent.setSplitOrderAllowedStatus(true); onExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(yesButton)

  def onExecute = (target: AjaxRequestTarget) => {
    try {
      window.close(target)
      mode match {
        case parent.ART_VIEW => parent.doArtSaveFunc(target)
        case parent.ST_VIEW  => parent.doStSaveFunc(target) 
      }
    } catch {
      case e: Throwable => log.error("",e) 
    }
  }//end of 
  
  /**
   * To respond no button
   */
  form.add(MSAjaxSubmitLink("no", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.info("User not confirmed the split order")
      parent.setSplitOrderAllowedStatus(false); onExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {}))
  
  /**
   * To respond cancel button
   */
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form ) 

  def onAbort = (target:AjaxRequestTarget) => {
	 window.close(target)
  }
  
  window.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {      
      //target.add(getPage())
      true
    }
  })
  
 /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");
}