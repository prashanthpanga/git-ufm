package net.metrosystems.base.web.component.radio
import org.apache.wicket.MarkupContainer
import org.apache.wicket.markup.html.form.RadioGroup
import org.apache.wicket.model.IModel
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.util.MSCompEnabled
import net.metrosystems.base.web.component.util.MSCompVisibility
import net.metrosystems.base.web.component.util.MSCompOnConfigure


object MSAjaxRadioGroup {

  def apply[T](id: String, model: IModel[T], funct: (AjaxRequestTarget) => Unit)(implicit settings: MSCompSettings): MSAjaxRadioGroup[T] = {
    new MSAjaxRadioGroup(id, model) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      var msSettings = settings
      def onUpdate(target: AjaxRequestTarget) { funct(target) }
    }
  }

  def apply[T](id: String, model: IModel[T], funct: (AjaxRequestTarget) => Unit, container: MarkupContainer)(implicit settings: MSCompSettings): MSAjaxRadioGroup[T] = {
    val msarg = new MSAjaxRadioGroup(id, model) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      var msSettings = settings
      def onUpdate(target: AjaxRequestTarget) { funct(target) }
    }
    container.add(msarg)
    msarg
  }

 }

abstract class MSAjaxRadioGroup[T](id: String, model: IModel[T])
  extends RadioGroup(id, model.asInstanceOf[IModel[T]]) {

  //  Do not override here - it is done in MSCompOnConfigure Trailt
  //  override def onConfigure() = { super.onConfigure}

}