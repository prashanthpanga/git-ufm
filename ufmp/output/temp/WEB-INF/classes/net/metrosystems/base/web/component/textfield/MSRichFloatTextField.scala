package net.metrosystems.base.web.component.textfield

import org.apache.wicket.MarkupContainer
import org.apache.wicket.model.IModel
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings }
import net.metrosystems.base.web.component.util.MSCompSettings.settings
import net.metrosystems.base.web.component.util.MSCompVisibility
import net.metrosystems.base.web.RootApp

/** @author Raju */
object MSRichFloatTextField {

  def apply(id: String, model: IModel[Float], scale: Int = 2)(implicit settings: MSCompSettings): MSRichFloatTextField = {
    new MSRichFloatTextField(id, model, scale) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      var msSettings = settings
    }
  }

  def apply(id: String, model: IModel[Float], container: MarkupContainer): MSRichGenTextField[_] = {
    val tf = MSRichFloatTextField(id, model)
    container add tf
    tf
  }

  def apply(id: String, model: IModel[Float], settings: MSCompSettings, container: MarkupContainer): MSRichGenTextField[_] = {
    val tf = MSRichFloatTextField(id, model)(settings)
    container add tf
    tf
  }
  

 /** QC21211 - fix
 * @param id
 * @param model
 * @param container
 * @param msSettings
 * @return
 */
  def apply(id: String, model: IModel[Float], container: MarkupContainer, scale: Int, isOldValueReq: Boolean)(implicit msSettings: MSCompSettings): MSRichFloatTextField = {
    val msrgt = MSRichFloatTextField(id, model, scale)(msSettings)
    msrgt.isOldValReq_=(isOldValueReq)
    container add msrgt
    msrgt
  }  

}

class MSRichFloatTextField(id: String, model: IModel[Float], scale: Int) extends MSRichGenTextField(id, FloatModel(model, scale)) {
 /* QC21211 - fix*/
  override def onModelChanging() {
    if (isOldValReq) oldVal = Option(model.getObject())
    super.onModelChanging()

  }
       
    this.add(new AttributeModifier("onfocus", "this.select();"))
    this.add(new AttributeModifier("onclick", "this.select();")) 
  this.add(new CurrencyFieldValidator())
}


