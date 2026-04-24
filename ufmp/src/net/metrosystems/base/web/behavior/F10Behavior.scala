package net.metrosystems.base.web.behavior

import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.markup.html.IHeaderContributor
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.request.resource.PackageResourceReference
import org.apache.wicket.markup.head.OnLoadHeaderItem

/**
 * MBo:
 * Implements the callback functionality needed for F10
 * If the behavior is added, the method which was given to constructor will be called when User hits f10 key stroke
 * This is used in MSFilterPanel
 *
 * see also F7Behavior
 */
class F10Behavior(callBackFunct: (AjaxRequestTarget) => Unit) extends AbstractDefaultAjaxBehavior() {

  /**
   * binds the callback to the parameter callBackFunct
   * Wicket AbstractDefautlBehaviour will call the respond method
   * here we use that method and call the passed Function callBackFunct
   */
  def respond(target: AjaxRequestTarget) {
    callBackFunct(target)
  }

//  override protected def getAjaxCallDecorator() = new BlockUIDecorator(true)

  //  def getStatelessHint() = false

  /**
   * this is the heard of this behavior : It adds the javascript
   * Parameters to javascript function wicketAjaxGet are:
   * 	url : wicket/page?0-1.IBehaviorListener.0-ajaxLink
   * 	successHandler  ,
   * 	failureHandler  ,
   *    condition	    ,
   * 	channel
   *  Default
   *  wicketAjaxGet( '""" + this.getCallbackUrl() + """', function() { }, function() { }, function() { return true }, 'ajaxChannel|d' );
   *  the parameter 'ajaxChannel|d' will set the wicket Channel - that will cause that wicket will ignore
   *  earlier ajax calls and will only respond to the last ... .
   */
  override def renderHead(comp: Component, response: IHeaderResponse) {

    val str =
      """
      
$(document).bind("keydown","f10",function(e){
    $.blockUI({message: '<h1>&nbsp;&nbsp;<img src="../.././img/throbber-slow.gif" />&nbsp;&nbsp;&nbsp;</h1>'});
    wicketAjaxGet( '""" + this.getCallbackUrl() + """', function() { }, function() { }, function() { $.unblockUI(); return true }, 'ajaxChannel|d' );
      
  return false;
  
});
	"""

//    response.renderOnLoadJavaScript(str)
    response.render(OnLoadHeaderItem.forScript(str))
  }

}