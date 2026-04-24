package net.metrosystems.base.web.behavior

import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.Component

object BlockingAjaxCallListener {
  def apply() = {
    new BlockingAjaxCallListener();
  }
}

class BlockingAjaxCallListener extends AjaxCallListener {
  override def getBeforeSendHandler(comp: Component): CharSequence = "{$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"../.././img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}"

  override def getSuccessHandler(comp: Component): CharSequence = "$.unblockUI();"
  override def getFailureHandler(comp: Component): CharSequence = "$.unblockUI();"
  override def getCompleteHandler(comp: Component): CharSequence = "$.unblockUI();"
}