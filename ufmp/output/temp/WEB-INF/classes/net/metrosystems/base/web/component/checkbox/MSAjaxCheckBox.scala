package net.metrosystems.base.web.component.checkbox

import org.apache.wicket.MarkupContainer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.form.AjaxCheckBox
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility }
import net.metrosystems.base.web.component.util.MSUpdateAttribs
import net.metrosystems.base.web.component.util.MSAjaxSettings
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes

object MSAjaxCheckBox {

  def apply(id: String, model: IModel[_], funct: (AjaxRequestTarget) => Unit)(implicit settings: MSAjaxSettings): MSAjaxCheckBox = {
    new MSAjaxCheckBox(id, model) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      val ajaxSettings = settings
      var msSettings = ajaxSettings.compSet
      def onUpdate(target: AjaxRequestTarget) { funct(target) }
    }
  }
  
//  def apply(id: String, model: IModel[_], funct: (AjaxRequestTarget) => Unit)(implicit settings: MSCompSettings): MSAjaxCheckBox = {
//    apply(id, model, funct)(settings)
//  }

  def apply(id: String, model: IModel[_], funct: (AjaxRequestTarget) => Unit, container: MarkupContainer)(implicit settings: MSAjaxSettings): MSAjaxCheckBox = {
    val msacb = new MSAjaxCheckBox(id, model) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      val ajaxSettings = settings
      var msSettings = ajaxSettings.compSet
      def onUpdate(target: AjaxRequestTarget) { funct(target) }
    }
    container.add(msacb)
    msacb
  }

  // container

  //  def apply(id: String, model: IModel[_], funct: (AjaxRequestTarget) => Unit,  container: MarkupContainer, isEnabled: Boolean = true)
  //    (implicit settings: MSCompSettings): MSAjaxCheckBox = {
  //    val a = MSAjaxCheckBox(id, model, funct)( settings)
  //    a.setEnabled(isEnabled)
  //    container add a
  //    a
  //  }
}

/**
 *  IModel has to be either Boolean or java.lang.Boolean
 *  If not respected, a class cassException will raise
 *
 *  Preferred Creation is to use one the apply Methods in the Companion Object
 *
 *  For SPECIAL PURPOSE one can use an anonymus inner class. To ensure that in
 *  onConfigure / onInitialize the super is called, these methods
 *  shall NOT be overwritten.
 *  Instead use the CustomOnInitialize /CustomOnConfigure Traits (Single Point Of Maintenance!)
 *  e.g.
 *
 *  val x = new MSAjaxCheckBox  {
 *  	var visibility: Boolean // set it to YOUR attribute for Visibility
 *    	var enabled: Boolean 	// set it to YOUR attribute for Enabled
 *      def onConf():Unit ={ ... YOUR IMPLEMENTATION ... }
 *  	...
 *  }
 *  Marcus
 */
abstract class MSAjaxCheckBox(id: String, model: IModel[_])
  extends AjaxCheckBox(id, model.asInstanceOf[IModel[java.lang.Boolean]]) with MSUpdateAttribs {
  implicit val ajaxSettings: MSAjaxSettings

  override def updateAjaxAttributes(attributes: AjaxRequestAttributes) {
    updateAjaxAttribs(attributes)
}
  //  Do not override here - it is done in MSCompOnConfigure Trailt
  //  override def onConfigure() = { super.onConfigure}

}