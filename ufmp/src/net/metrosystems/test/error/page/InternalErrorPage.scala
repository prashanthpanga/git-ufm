package net.metrosystems.test.error.page

import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.basic.Label
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.ufm.generalparameter.GeneralParameter
import org.apache.wicket.ajax.markup.html.AjaxLink

class InternalErrorPage(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
	log.debug("Internal Error")
  def pageCaption: String = "Internal Error"   //shown Title
  override def title = "Exception"   //Title in Browser Bar
  def yellowPanel = new EmptyPanel("yellowPanel")  
  def buttonPanel = new EmptyPanel("buttonPanel")
	  
  override def onInitialize() {
    super.onInitialize() 
    this.menulv.setVisible(false)
    this.add(new Label("errortxt", "Internal Error Is Occurred!"))
  }//end of onInitialize
 	
	/**
   * Creation of Testdata for Store Screen
   */
  val logoinLink = new AjaxLink("loginLink") {
	  def onClick(target: AjaxRequestTarget) {
	  	try {
	  		log.debug("Open login screen.") 	
	  		setResponsePage(classOf[GeneralParameter])
	  	} catch {
	  		case e:Exception => log.error("" , e)
	  	}
	  }
	  
	  def onError(target: AjaxRequestTarget) {
		  println("error occurred")
	  }
  }
  
  val logoinLinkWmc = new WebMarkupContainer("logoinLinkWmc")
  logoinLinkWmc.setOutputMarkupId(true)
  logoinLinkWmc.setOutputMarkupPlaceholderTag(true) 
  logoinLinkWmc add logoinLink 
  
  this.add(logoinLinkWmc)
	
	
	
	
	log.debug("Internal Error done...")
}//end of ErrorPage404