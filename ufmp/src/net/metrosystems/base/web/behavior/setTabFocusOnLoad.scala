package net.metrosystems.base.web.behavior

import org.apache.wicket.Component
import org.apache.wicket.ajax.{AbstractDefaultAjaxBehavior, AjaxRequestTarget}
import org.apache.wicket.markup.head.IHeaderResponse

class setTabFocusOnLoad extends AbstractDefaultAjaxBehavior{

  def respond(target: AjaxRequestTarget) {
  }
  
  override def renderHead(comp: Component, response: IHeaderResponse) {
    super.renderHead(comp, response)
    val TabLoad = """$('input.[tabIndex=1]').focus();"""
    
    //response.renderOnLoadJavaScript(TabLoad);
  }
  
}