package net.metrosystems.base.web.component.link

import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility }
import org.apache.wicket.MarkupContainer
import net.metrosystems.base.web.component.util.MSUpdateAttribs
import net.metrosystems.base.web.component.util.MSAjaxSettings
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener

object MSAjaxSubmitLink {
  def apply(id: String, form: Form[_],
    submitFct: (AjaxRequestTarget, Form[_]) => Unit,
    errFct: (AjaxRequestTarget, Form[_]) => Unit)(implicit settings: MSAjaxSettings): MSAjaxSubmitLink = {
    new MSAjaxSubmitLink(id, form) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
//      settings.aclList += BlockingAjaxCallListener()
      val ajaxSettings = settings
      var msSettings = settings.compSet
      override def onSubmit(target: AjaxRequestTarget, form: Form[_]) {
        super.onSubmit()
        submitFct(target, form)
      }
      override def onError(target: AjaxRequestTarget, form: Form[_]) {
        submitFct(target, form)
      }
    }
  }
  
  def apply(id: String, form: Form[_],
    submitFct: (AjaxRequestTarget, Form[_]) => Unit,
    errFct: (AjaxRequestTarget, Form[_]) => Unit,
    container: MarkupContainer)(implicit settings: MSAjaxSettings): MSAjaxSubmitLink = {
    val msal = apply(id, form, submitFct, errFct)(settings)
    container.add(msal)
    msal
  }
}

abstract class MSAjaxSubmitLink(id: String, form: Form[_])
  extends AjaxSubmitLink(id, form) with MSUpdateAttribs {
  implicit val ajaxSettings: MSAjaxSettings

  override def updateAjaxAttributes(attributes: AjaxRequestAttributes) {
    super.updateAjaxAttributes(attributes)
    attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
    updateAjaxAttribs(attributes)
  }
}
