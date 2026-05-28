package net.metrosystems.ufm.orderschema.osgroupmaintenance.comp

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.validation.validator.StringValidator
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener


/**
 * This panel is to create a new cutoff time
 * User will give his input and on clicking a new cuttoff time will be added
 */
class OSAddGroupPanel(id: String, window: MSModalWindow,
  parent: OSGroupPanel, mode: String) extends MSFilterPanel(id, window) {
  var isEnableOk = true
  val form = new Form("AddGroupForm")
  add(form)
  
  var txtField = MSRichGenTextField("GroupName", VarModel(parent.newGroupName, parent.newGroupName_=))  
  txtField.setOutputMarkupId(true)
  txtField.add(StringValidator.maximumLength(128))
  form.add(txtField)  
  f7FocusComp = txtField
  
  /* If we use MSSubmitLink, the form is not submitting properly, so replaced with
	 * AjaxSubmitLink */
  var okSubmitLink = new MSSubmitLink("a", null) {
    override def onSubmit() { /* Nothing to do */ }
  }

  /**
   * To respond OK button
   */
  var okButton = new AjaxSubmitLink("ok", form) {
    override def onSubmit(target: AjaxRequestTarget, form: Form[_]) {
      if(parent.newGroupName != null && !(parent.newGroupName.trim().equals(""))) {
        isEnableOk = false
        val hasElementAlready = parent._masterList.map(_.name.toUpperCase())
        if (hasElementAlready.contains(parent.newGroupName.toUpperCase())) {
          parent.getMainPage.showInfo("osGroupNameExists", target)
        } else {
          super.onSubmit()
          onExecute(target)
        }
      } else {
        parent.getMainPage.showInfo("osGroupNameMandatory", target)
      }    	
    }
    override def onError(target: AjaxRequestTarget, form: Form[_]) = {}
    
    override protected def onConfigure() = {
      super.onConfigure()
      setEnabled(isEnableOk)
    }
    
    override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
      super.updateAjaxAttributes(attributes)
      attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
    }
  }
  form.add(okButton)

  def onExecute = (target: AjaxRequestTarget) => {
    try {
      mode match {
        case parent.ADD_MODE => {          
          if(parent.addNewGroup(target)) {            
            //target.add(getPage())
            window.close(target)
          } else {
            isEnableOk = true
          }                   
        }
            
        case parent.EDIT_MODE => {
          if (parent.editGroup(target)) {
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
  }//end of 
  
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