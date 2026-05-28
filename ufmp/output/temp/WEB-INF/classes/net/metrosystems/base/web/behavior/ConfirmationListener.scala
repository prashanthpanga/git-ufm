package net.metrosystems.base.web.behavior

import org.apache.wicket.Component
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.behavior.AbstractAjaxBehavior
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.markup.head.JavaScriptHeaderItem
import org.apache.wicket.request.resource.JavaScriptResourceReference
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.behavior.Behavior
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.RootWebpage


object ConfirmationListener {
  def apply(rootWebPage: RootWebpage, key: String) = new AjaxCallListener {
  override protected def getPrecondition(comp: Component): CharSequence = {
//    ";if( "+ isMsgReq.toString + " && !confirm('" + rootWebPage.getKeyVal(key) + "')) return false; "
    ";if(!confirm('" + rootWebPage.getKeyVal(key) + "')) return false; "
  }
  }
  //, isMsgReq:() =>Boolean = () => true
  def apply(rootWebPage: RootWebpage, key: String, isMsgReq:() =>Boolean) = new AjaxCallListener {
  override protected def getPrecondition(comp: Component): CharSequence = {
    ";if( "+ isMsgReq().toString + " && !confirm('" + rootWebPage.getKeyVal(key) + "')) return false; "
  }  
  
}

//private[behavior] class ConfirmationBehavior(rootWebPage: RootWebpage, key: String) extends AjaxCallListener {
//  override protected def getPrecondition(comp: Component): CharSequence = {
//    ";if(!confirm('" + rootWebPage.getKeyVal(key) + "')) return false; "
//  }
}//end of class.
