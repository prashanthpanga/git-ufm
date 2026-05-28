package net.metrosystems.test.error.page

import org.apache.wicket.request.mapper.parameter.PageParameters

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.panel.EmptyPanel

class PageExpiredError(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
	log.debug("Page Expired Error")
  def pageCaption: String = "Page Is Expired"   //shown Title
  override def title = "Exception Test"   //Title in Browser Bar
  def yellowPanel = new EmptyPanel("yellowPanel")  
  def buttonPanel = new EmptyPanel("buttonPanel")
	  
  override def onInitialize() {
    super.onInitialize()  
    
    this.add(MSLabel("errortxt", "Page Expired Error Is Occurred!"))
  }//end of onInitialize
 
	log.debug("Page Expired Error done...")
}//end of ErrorPage404