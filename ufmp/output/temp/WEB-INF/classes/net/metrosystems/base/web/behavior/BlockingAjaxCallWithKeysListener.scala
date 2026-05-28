package net.metrosystems.base.web.behavior

import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.Component

object BlockingAjaxCallWithKeysListener {
  def apply() = {
    new BlockingAjaxCallWithKeysListener();
  }
}

class BlockingAjaxCallWithKeysListener extends AjaxCallListener {
  override def getBeforeSendHandler(comp: Component): CharSequence = "{$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"../.././img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});shouldBeBlocked=true;}"

  override def getSuccessHandler(comp: Component): CharSequence = "{$.unblockUI();shouldBeBlocked=false;}"
  override def getFailureHandler(comp: Component): CharSequence = "{$.unblockUI();shouldBeBlocked=false;}"
  override def getCompleteHandler(comp: Component): CharSequence = "{$.unblockUI();shouldBeBlocked=false;}"
    
}
