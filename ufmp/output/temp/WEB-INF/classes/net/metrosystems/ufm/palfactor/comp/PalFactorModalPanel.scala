package net.metrosystems.ufm.palfactor.comp
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.validation.validator.PatternValidator
import org.apache.wicket.validation.validator.StringValidator
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.ufm.mms.service.MMSStoreService
import net.metrosystems.ufm.palfactor.entity.PalFactorEntity
import net.metrosystems.ufm.palfactor.service.PalFactorService
import net.metrosystems.base.web.component.textfield.MSNumberTextField
import net.metrosystems.ufm.palfactor.validators.PalFactorMaxLengthValidator
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.palfactor.entity.PalFactorEntity
import net.metrosystems.ufm.palfactor.entity.PalFactorEntity
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink


class PalFactorModalPanel (id: String, window: MSModalWindow,
  parent: PalFactorPanel, editMode: Boolean) extends MSFilterPanel(id, window) {

  def selectedRow: PalFactorEntity = parent.selectedRow
  val originalSelectedRow = UFMUtils.deepCopy(parent.selectedRow)
  val form = new Form("form")
  add(form)

  def converter(s: String) = {
    
    if (Option(s) != None) Option(s.toLong) else None
  }


 form add buildTextField("artNr",VarModel(selectedRow.artNr), false)
 form add buildTextField("var",VarModel(selectedRow.varNr), false)
 form add buildTextField("bundle",VarModel(selectedRow.gebiNr), false)
 form add buildTextField("supplier",VarModel(selectedRow.suppNo), false)
 form add buildTextField("palFactor", VarModel(selectedRow.palFactor, selectedRow.palFactor_=), true)

 def buildTextField(id: String, model: VarModel[String], isEnabled: Boolean)={
	var textField: MSRichGenTextField[String] = new MSRichGenTextField(id,  model)
  	textField.setOutputMarkupId(true)
  	textField.add(new PatternValidator("[0-9]+"))
  	textField.add(new PalFactorMaxLengthValidator)
  	textField.setEnabled(isEnabled)
  	textField
  }
  
  /**
   * To respond OK button
   * ;
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      onExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okButton)

  def onExecute = (target: AjaxRequestTarget) => {

    try {
    	  if (!isEqual(originalSelectedRow, selectedRow) ){
    	    if (selectedRow.getChangeType == StateChangeType.NONE) selectedRow.setChangeType(StateChangeType.UPDATE)
    	    parent.getScreen.btnPanel.isSaveEnabled = true
    	    target add parent.getScreen.btnPanel.wmc
    	  } 
          target.add(getPage())
          window.close(target)
    } catch {
      case e: Throwable => log.error("",e)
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

//  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onblur");

  def isEqual(ent1: PalFactorEntity, ent2: PalFactorEntity): Boolean = {
    ((ent1.artNr == ent2.artNr) && (ent1.varNr == ent2.varNr) && (ent1.gebiNr == ent2.gebiNr) && (ent1.palFactor == ent2.palFactor))
  }

}