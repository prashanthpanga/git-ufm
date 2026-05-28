package net.metrosystems.base.web.component.label

import org.apache.wicket.MarkupContainer
import org.apache.wicket.markup.html.basic.Label
import org.apache.wicket.model.IModel

import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.util.{MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility}
import net.metrosystems.base.web.model.VarModel

object MSLabel {


  def apply[T](id: String, label: T)(implicit settings: MSCompSettings): MSLabel[T] = {
    MSLabel(id, VarModel[T](label))(settings)
  }

  def apply[T](id: String, model: IModel[T])(implicit settings: MSCompSettings): MSLabel[T] = {
    new MSLabel(id, model) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      var msSettings = settings
    }
  }
 

  // Container
//  def apply(id: String, container: MarkupContainer): MSLabel[String] = {
//    val lbl = MSLabel(id, VarModel(id))
//    container add lbl
//    lbl
//  }

  def apply[T](id: String, label: T, container: MarkupContainer)(implicit settings: MSCompSettings): MSLabel[T] = {
    val lbl = MSLabel(id, VarModel[T](label))(settings)
    container add lbl
    lbl
  }

  def apply[T](id: String, model: IModel[T], container: MarkupContainer)(implicit settings: MSCompSettings): MSLabel[T] = {
    val lbl = MSLabel(id, model)(settings)
    container add lbl
    lbl
  }
}
/**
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
class MSLabel[T](id: String, model: IModel[T]) extends Label(id, model) {
  override def getLocale() = {
    RootApp.getDBLocale4Number
  }
  //  implicit var msSettings: MSCompSettings
  override def onConfigure() = { super.onConfigure }
}