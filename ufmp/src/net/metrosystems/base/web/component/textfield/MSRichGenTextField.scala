package net.metrosystems.base.web.component.textfield

import org.apache.wicket.MarkupContainer
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.util.{MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility}
import org.apache.wicket.markup.html.form.TextField

/**
 * @author l.r.kandimalla
 *
 */
object MSRichGenTextField {

   /**
 * @param id
 * @param model
 * @param settings
 * @return
 */
def apply[T](id: String, model: IModel[T])(implicit settings: MSCompSettings): MSRichGenTextField[T] = {
    val res = MSRichGenTextField(id, model, model.getObject().getClass) { settings }
    res
  }
  /**
   *
   * @param id
   * @param model
   * @param classtype
   * @return
   *
   * In general there should be no reason to give anohter type, but however ...
   */
  /**
 * @param id
 * @param model
 * @param classtype
 * @param settings
 * @return
 */
def apply[T](id: String, model: IModel[T], classtype: java.lang.Class[_ <: T])(implicit settings: MSCompSettings): MSRichGenTextField[T] = {
    val res = new MSRichGenTextField(id, model) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
     
      var msSettings = settings
    }
   res.setType(classtype)
    res
  }

  // container
  
  /**
 * @param id
 * @param model
 * @param container
 * @param msSettings
 * @return
 */
  def apply[T](id: String, model: IModel[T], container: MarkupContainer, isOldValueReq: Boolean = false)(implicit msSettings: MSCompSettings): MSRichGenTextField[T] = {
    val msrgt = MSRichGenTextField(id, model)(msSettings)
    msrgt.isOldValReq_=(isOldValueReq)
    container add msrgt
    msrgt
  }

  /**
 * @param id
 * @param model
 * @param classtype
 * @param container
 * @param msSettings
 * @return
 */
def apply[T](id: String, model: IModel[T], classtype: java.lang.Class[_ <: T], container: MarkupContainer)(implicit msSettings: MSCompSettings): MSRichGenTextField[T] = {
    val msrgt = MSRichGenTextField(id, model, classtype)(msSettings)
    container add msrgt
    msrgt
  }

  
  
  /**
   * @param tf
   * @return
   */
  def unapply[T](tf: MSRichGenTextField[T]): T = {
    tf.getModelObject()
  }
}

/**
 * @param <T>
 */
class MSRichGenTextField[T](id: String, model: IModel[T]) extends TextField(id, model) {
  var isOldValReq = false
  var oldVal: Option[Any] = None
 
  override def getLocale() = {
    RootApp.getDBLocale4Number
  }

/* QC21211 - fix 
 *  override def onModelChanging() {
    if (isOldValReq) oldVal = Option(model.getObject())
    super.onModelChanging()

  }*/
}