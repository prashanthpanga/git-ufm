package net.metrosystems.test.error.page

import org.apache.wicket.markup.html.basic.Label
import org.apache.wicket.request.mapper.parameter.PageParameters

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel

class AccessDeniedError(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
	log.debug("Access Denied Error")
  def pageCaption: String = "Access Is Denied"   //shown Title
  override def title = "Exception Test"   //Title in Browser Bar
  def yellowPanel = new EmptyPanel("yellowPanel")  
  def buttonPanel = new EmptyPanel("buttonPanel")
	  
  override def onInitialize() {
    super.onInitialize()  
    
    this.add(new Label("errortxt", "Access Denied Error Is Occurred!"))
  }//end of onInitialize
 
	log.debug("Access Denied Error done...")
}//end of ErrorPage404