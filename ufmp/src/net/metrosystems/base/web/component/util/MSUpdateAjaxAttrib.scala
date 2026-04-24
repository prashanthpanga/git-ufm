package net.metrosystems.base.web.component.util

import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.ajax.attributes.AjaxCallListener
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget

object MSUpdateAttribs {
  type AjaxAware = { def updateAjaxAttributes(a: AjaxRequestAttributes) }

  implicit val alcList: ListBuffer[AjaxCallListener] = new ListBuffer()

  implicit val updateAjaxAttribsFct: (AjaxRequestAttributes) => AjaxRequestAttributes =
    (attr: AjaxRequestAttributes) => {
      attr.setAllowDefault(true);
      attr
    }

}

/* using updateAjaxAttributes  is a little tricky :-(
 * Ajax in Wicket works as follows:
 * Any Ajax class has a Method that returns a default behaviour, which it creates as an inner class.
 * The behavior has a method updateAjaxAttributes (from AbstractAjaxDefaultBehaviour), 
 * which is overwritten in the inner class and calls the updateAttributes of the embedding Component itself.
 * The behaviour is added in OnInitalize to the Ajax Component.
 * 
 * The problem is that this updateAjaxAttributes of the Component is just a method - it does not belong to ANY Trait or interface,
 * so you cannot create a trait that overwrites updateAjaxAttributes. (You would have to write a trait for any Ajax Component ...) 
 * in order to be able to override the updateAjaxAttributes. 
 * 
 * On the other hand the Behavior differs within the Ajax classes - depending on which ajax funcitonallity is needed.
 * To capture this the updateAjaxAttributes for all AjaxBehaviors would have to be adapted - in Wicket itself.
 * 
   We have to overwrite the method updateAjaxAttributes in all our own AjaxComponents and to mix in a trait as
 * well as giving the ajaxcallListeners and the function for updating the attributes as parameters .
 * 
 */
trait MSUpdateAttribs {
  //  self type does not help  - super.updateAjaxAttributes is still not allowded :-(
  //  this : AbstractDefaultAjaxBehavior=>

  // override to add AjaxCallListener
  val ajaxSettings: MSAjaxSettings

  def updateAjaxAttribs(attributes: AjaxRequestAttributes) {
    //    println("called MBUpdateAjax")
    ajaxSettings.updateAjaxAttrbutesFct(attributes)
    ajaxSettings.aclList.foreach(attributes.getAjaxCallListeners().add(_))
  }
}
