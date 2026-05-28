package net.metrosystems.base.web.behavior

import org.apache.wicket.Component
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import org.apache.wicket.markup.head.OnDomReadyHeaderItem
import org.apache.wicket.ajax.AjaxRequestTarget

/**
 * not used by now - instead we use wicket internal ajax function focus
 */
class SetFocusOnLoadBehavior extends AbstractDefaultAjaxBehavior {


  override def renderHead(component: Component, response: IHeaderResponse) {
    super.renderHead(component, response);
    response.render(OnDomReadyHeaderItem.forScript("document.getElementById('" + component.getMarkupId() + "').focus();"))
    //    iHeaderResponse.renderOnLoadJavaScript("document.getElementById('" + comp.getMarkupId() + "').focus();");
  }
  
  override def respond(target: AjaxRequestTarget) = {}

}