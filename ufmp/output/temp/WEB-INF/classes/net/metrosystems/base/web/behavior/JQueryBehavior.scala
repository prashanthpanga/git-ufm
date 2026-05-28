package net.metrosystems.base.web.behavior

import org.apache.wicket.Component
import org.apache.wicket.behavior.Behavior
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.request.resource.PackageResourceReference
import org.apache.wicket.markup.head.JavaScriptHeaderItem
import org.apache.wicket.request.resource.JavaScriptResourceReference

/** this adds the JQuery Libs to the header 
 * 
 */
@SerialVersionUID(1L)
class JQueryBehavior extends Behavior {

  val JQUERY_HOTKEYS = "jquery.hotkeys-0.7.9.min.js";
  val JQUERY_BLOCKUI = "jquery.blockUI.js"
  val JQUERY_EASE = "jquery.easing.1.3.js"  
  val METRO_HEAD = "metroheadscript.js"
    
  override def renderHead(component: Component, response: IHeaderResponse) {
    super.renderHead(component, response);
    response.render(JavaScriptHeaderItem.forReference(new JavaScriptResourceReference(classOf[JQueryBehavior], JQUERY_HOTKEYS)))
    response.render(JavaScriptHeaderItem.forReference(new JavaScriptResourceReference(classOf[JQueryBehavior], JQUERY_BLOCKUI)))
    response.render(JavaScriptHeaderItem.forReference(new JavaScriptResourceReference(classOf[JQueryBehavior], JQUERY_EASE)))
    response.render(JavaScriptHeaderItem.forReference(new JavaScriptResourceReference(classOf[JQueryBehavior], METRO_HEAD)))

  }

}