package net.metrosystems.ufm.common.errorpage

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.basic.Label
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootWebpage
import org.apache.wicket.ajax.markup.html.AjaxLink

@serializable
class InternalError(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
	log.debug("Internal Error")
  def pageCaption: String = "Internal Error"   //shown Title
  override def title = "Exception"   //Title in Browser Bar
  def yellowPanel = new EmptyPanel("yellowPanel")  
  def buttonPanel = new EmptyPanel("buttonPanel")
	  
  override def onInitialize() {
    super.onInitialize() 
    this.menulv.setVisible(false)    
  }//end of onInitialize
	log.debug("Internal Error done...")
}//end of ErrorPage404