package net.metrosystems.base.web.component.button

import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.util.MSUpdateAttribs
import net.metrosystems.base.web.component.util.MSAjaxSettings
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import org.apache.wicket.MarkupContainer
import net.metrosystems.base.web.component.util.MSCompVisibility
import net.metrosystems.base.web.component.util.MSCompEnabled
import net.metrosystems.base.web.component.util.MSCompOnConfigure

/**
 *
 */
object MSAjaxButton {

  def apply(id: String,
    submitFct: (AjaxRequestTarget, Form[_]) => Unit,
    errFct: (AjaxRequestTarget, Form[_]) => Unit): MSAjaxButton = {
    new MSAjaxButton(id) {

      override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
        super.updateAjaxAttributes(attributes);
        attributes.getAjaxCallListeners().add(BlockingAjaxCallListener());
      }
      override def onSubmit(target: AjaxRequestTarget, form: Form[_]) {
        super.onSubmit()
        submitFct(target, form)
      }
      override def onError(target: AjaxRequestTarget, form: Form[_]) {
        submitFct(target, form)
      }
      
    }
  }

  def apply(id: String,
    submitFct: (AjaxRequestTarget, Form[_]) => Unit,
    errFct: (AjaxRequestTarget, Form[_]) => Unit,
    container: MarkupContainer): MSAjaxButton = {
    val msal = apply(id, submitFct, errFct)
    container.add(msal)
    msal
  }
}

abstract class MSAjaxButton(id: String) extends AjaxButton(id: String){
}