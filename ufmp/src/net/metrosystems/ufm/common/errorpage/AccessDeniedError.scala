package net.metrosystems.ufm.common.errorpage

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.link.MSAjaxLink

class AccessDeniedError(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
	log.debug("Access Denied Error")
  def pageCaption: String = "AccessDenied Error"   //shown Title
  override def title = "Exception"   //Title in Browser Bar
  def yellowPanel = new EmptyPanel("yellowPanel")  
  def buttonPanel = new EmptyPanel("buttonPanel")
	  
  override def onInitialize() {
    super.onInitialize() 
    this.menulv.setVisible(false)
    this.add(MSLabel("errortxt", "Access Denied Error Is Occurred!"))
  }//end of onInitialize
//#W6S	
//  val logoinLink = new MSAjaxLink("loginLink") {
//	  def onClick(target: AjaxRequestTarget) {
//	  	try {
//	  		log.debug("Open login screen.") 	
//	  		/* To show the required page, by giving the appropriate url */
//	  		getRequestCycle().scheduleRequestHandlerAfterCurrent(new RedirectRequestHandler(getTargetUrl))
//	  	} catch {
//	  		case e:Exception => log.error("" ,e)
//	  	}
//	  }
//	  
//	  def onError(target: AjaxRequestTarget) {
//		  log.debug("error occurred")
//	  }
//  }
  val logoinLinkOnClick = (target: AjaxRequestTarget) =>  {
	  	try {
	  		log.debug("Open login screen.") 	
	  		/* To show the required page, by giving the appropriate url */
	  		getRequestCycle().scheduleRequestHandlerAfterCurrent(new RedirectRequestHandler(getTargetUrl))
	  	} catch {
	  		case e:Exception => log.error("" ,e)
	  	}
	  }
  val logoinLink = MSAjaxLink("loginLink", logoinLinkOnClick, logoinLinkWmc) 
//#W6E  
  val logoinLinkWmc = new WebMarkupContainer("logoinLinkWmc")
  logoinLinkWmc.setOutputMarkupId(true)
  logoinLinkWmc.setOutputMarkupPlaceholderTag(true) 
  
  this.add(logoinLinkWmc)
  
  /* To get the page parameters,  */
  val getparams = doGetPageParams
  def doGetPageParams = {
  	/* If required we can show the message in feed back panel also 
  	var value1 = rootPageParameters.get("key1")
  	log.debug("The sending eksg value:" + value1)
  	info(value1)
  	error(value1) */
  }//end of doGetPageParams
  
  /* To get the url of required page, once user clicks 
   * on the link on error page */
  def getTargetUrl():String = {
  	var appUrl = getSession().asInstanceOf[RootSession].appURL
    if (RootApp.isLocal) {
      //appUrl = "http://localhost:8080/de_ufmII/"
      appUrl = "http://localhost:8080/ufmplus/ufmplus/"
    } else {
      appUrl = appUrl.substring(0, appUrl.indexOf("/new"))
    }
  	
  	appUrl
  }//end of getTargetUrl
 
	log.debug("Access Denied Error done...")
}//end of ErrorPage404