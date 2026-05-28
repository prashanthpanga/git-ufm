package net.metrosystems.test.error.page

import org.apache.wicket.markup.html.basic.Label
import org.apache.wicket.request.mapper.parameter.PageParameters

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel

class ErrorPage404(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
	log.debug("creating ErrorPage404")
  def pageCaption: String = "Exception Test, pageCaption"   //shown Title
  override def title = "Exception Test, title"   //Title in Browser Bar
  def yellowPanel = new EmptyPanel("yellowPanel")  
  def buttonPanel = new EmptyPanel("buttonPanel")
	  
  override def onInitialize() {
    super.onInitialize()      
    this.add(new Label("404", "Page Not Found!"))
  }//end of onInitialize
 
	log.debug("creating ErrorPage404 done...")
}//end of ErrorPage404