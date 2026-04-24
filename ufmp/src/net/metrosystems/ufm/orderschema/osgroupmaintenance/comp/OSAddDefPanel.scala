package net.metrosystems.ufm.orderschema.osgroupmaintenance.comp

import scala.annotation.serializable
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.validation.validator.StringValidator
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.orderschema.entity.OSGroupDefEntity
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

/**
 * This panel is to create a new cutoff time
 * User will give his input and on clicking a new cuttoff time will be added
 */
class OSAddDefPanel(id: String, window: MSModalWindow, modalEnty: OSGroupDefEntity, parent: OSGroupPanel, mode: String, pageParameters: PageParameters) extends MSFilterPanel(id, window) {
  var isEnableOk = true 
  val form = new Form("AddGroupDefForm")
  add(form)
  
  val validFrom = new MSRichDateTextField("addDefValidFrom", VarModel(modalEnty.validFrom, modalEnty.validFrom_=))
  validFrom.setEnabled(mode.equals(parent.ADD_MODE))
  validFrom.setOutputMarkupId(true)
  form.add(validFrom)
    
  val validTill = new MSRichDateTextField("addDefValidTill", VarModel(modalEnty.validTill, modalEnty.validTill_=))
  validTill.setOutputMarkupId(true)
  form.add(validTill)  
  f7FocusComp = validTill
    
  var comment = MSRichGenTextField("addDefComment", VarModel(modalEnty.comment, modalEnty.comment_=))
  comment.setOutputMarkupId(true)
  comment.add(StringValidator.maximumLength(128))
  form.add(comment)  
  
  
  var holidayShift = MSCheckBox("addDefHolidayShift", VarModel(modalEnty.NoholidayShift,modalEnty.NoholidayShift_=))
 
  holidayShift.setOutputMarkupId(true)
  form.add(holidayShift) 
  
  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      val sb = parent.validation.isValidDefValidFrom(modalEnty, parent.selGroup, mode)
      if(sb.length() > 0) {
        parent.getMainPage.showInfoMsg(sb.toString(), target)
      } else { 
        isEnableOk = false
    	onExecute(target) 
      } 
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okButton)

 
  def onExecute = (target: AjaxRequestTarget) => {
    try {
      mode match {
        case parent.ADD_MODE => {
          if (parent.addNewDef(target, modalEnty)) {
            //target.add(getPage())
            window.close(target)
          } else {
            isEnableOk = true
          }
        }
        case parent.EDIT_MODE => {
          modalEnty.resetChangeType; modalEnty.setChangeType(StateChangeType.UPDATE);
          if (parent.editDef(target, modalEnty)) {
            //target.add(getPage())
            window.close(target)
          } else {
            isEnableOk = true
          }
        }
        case _ => Unit
      }
    } catch {
      case e: Throwable => log.error("",e)
    }
  }//end of onExecute
  
  /**
   * To respond cancel button
   */
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form ) 

  def onAbort = (target:AjaxRequestTarget) => {
	  log.trace("...called onAbort")
	  //target.add(getPage())
	  parent.getMainPage.removeMsg(target)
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