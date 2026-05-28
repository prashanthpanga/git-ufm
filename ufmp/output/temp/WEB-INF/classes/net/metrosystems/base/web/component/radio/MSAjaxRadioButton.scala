package net.metrosystems.base.web.component.radio


import org.apache.wicket.MarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility }
import org.apache.wicket.markup.html.form.Radio

object MSAjaxRadioButton {

  def apply[T](id: String, model: IModel[T], funct: (AjaxRequestTarget) => Unit)(implicit settings: MSCompSettings): MSAjaxRadioButton[T] = {
    new MSAjaxRadioButton(id, model) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      var msSettings = settings
      def onUpdate(target: AjaxRequestTarget) { funct(target) }
    }
  }

  def apply[T](id: String, model: IModel[T], funct: (AjaxRequestTarget) => Unit, container: MarkupContainer)(implicit settings: MSCompSettings): MSAjaxRadioButton[T] = {
    val msarb = new MSAjaxRadioButton(id, model) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      var msSettings = settings
      def onUpdate(target: AjaxRequestTarget) { funct(target) }
    }
    container.add(msarb)
    msarb
  }

 }



abstract class MSAjaxRadioButton[T](id: String, model: IModel[T]) extends Radio(id, model) {

  //  Do not override here - it is done in MSCompOnConfigure Trailt
  //  override def onConfigure() = { super.onConfigure}

}