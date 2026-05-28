
package net.metrosystems.ufm.common.errorpage

import java.lang.Override
import org.apache.wicket.protocol.http.PageExpiredException
import org.apache.wicket.request.cycle.IRequestCycleListener
import org.apache.wicket.request.cycle.RequestCycle
import org.apache.wicket.request.http.WebResponse
import org.apache.wicket.request.IRequestCycle
import org.apache.wicket.request.IRequestHandler
import org.apache.wicket.request.Url
import org.apache.wicket.WicketRuntimeException
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.session.RootSession
import org.apache.wicket.core.request.handler.ListenerInvocationNotAllowedException
import org.apache.wicket.core.request.mapper.StalePageException

/* Class to handle request cycle listener methods */
class RequestCycleHandler extends IRequestCycleListener {	
	var mySession: RootSession = null
	def onBeginRequest(cycle: RequestCycle) : Unit = {}
	def onEndRequest(cycle: RequestCycle) : Unit = {}
	def onDetach(cycle: RequestCycle) : Unit = {} 

	def  onException(cycle: RequestCycle , ex: Exception) : IRequestHandler = {		
		/* optionally do something here when there's an exception
		   then, return the appropriate IRequestHandler, or "null"
		   to let another listener handle the exception */
		var irh = new IRequestHandler() {					
			@Override 
      def respond(requestCycle: IRequestCycle ): Unit = {
				log.debug("This is respond method of onException" + ex)						
				log.debug("Message: " ,ex) 
				log.debug("Class: " + ex.getClass())
        //+"page:"+ex.asInstanceOf[StalePageException].getPage
       // cycle.getResponse().asInstanceOf[WebResponse].sendRedirect(""+ex.asInstanceOf[StalePageException].getPage)
			}			
			@Override 
      def detach(requestCycle: IRequestCycle ): Unit = {
				log.debug("This is detach method of onException" + ex)
			} 
		}
		
		try {
			/* Get the web response */
			var response = cycle.getResponse().asInstanceOf[WebResponse]
			if (ex.isInstanceOf[PageExpiredException]) {
				exceptionInfo(ex)
				log.error("Show PageExpiredException respective page")
				response.sendRedirect("./net.metrosystems.ufm.common.errorpage.PageExpiredError")
			} else if(ex.isInstanceOf[StalePageException]) {
        val request = cycle.getRequest
        /*log.info("request.getQueryParameters:"+ request.getQueryParameters.getParameterNames)
        log.info("request.getContextPath:"+ request.getContextPath)
        log.info("request.getOriginalUrl:"+ request.getOriginalUrl)
        log.info("request.getPrefixToContextPath:"+ request.getPrefixToContextPath)
        log.info("request.getRequestParameters.getParameterNames:"+ request.getRequestParameters.getParameterNames)
        log.info("request.getUrl:"+ request.getUrl)
        log.info("request.getClientUrl:"+ request.getClientUrl)*/
        val stalePageURL = request.getClientUrl.toString().replaceFirst("wicket/bookmarkable/","./" )
        log.info("stalePageURL:"+ stalePageURL)
        //Refresh the stale page 
        response.sendRedirect(stalePageURL)
   
        //response.sendRedirect("./net.metrosystems.ufm.ordermaintenance.OMScreen?2&amp%3BparamPUAR=115&amp%3BparamAssortment=CARNES+BBXD&amp%3BparamOrderType=*&amp%3BparamOrderDay=12.07.2019&amp%3BparamDelDayFrom=13.07.2019&amp%3BparamDelDayUntil=13.07.2019&amp%3BparamDc=35909&amp%3BparamSelStNos&amp%3BparamStIdLbl")
        
      } else if (ex.isInstanceOf[WicketRuntimeException]) {							
				exceptionInfo(ex)
				log.error("Show WicketRuntimeException respective page")									
				//response.sendRedirect("./net.metrosystems.ufm.common.errorpage.InternalError")
			} else if (ex.isInstanceOf[ListenerInvocationNotAllowedException]) {							
				log.warn("User has clicked on a disabled component and so the request is ignored")								
				//response.sendRedirect("./net.metrosystems.ufm.common.errorpage.InternalError")
			} else {
				exceptionInfo(ex)
				log.error("Show related error page")
				/* Check for AccessDeniedError, if required and show this 
				response.sendRedirect("./net.metrosystems.ufm.common.errorpage.AccessDeniedError") */
				response.sendRedirect("./net.metrosystems.ufm.common.errorpage.InternalError")
			}			
		} catch {
			case e: Exception => { 
				log.error("Unable to show error page:" ,e)
				log.error("Source Exception is:" ,ex)
			}
		}//end of exception check.		
		
		irh
	}//end of onException
	
	def exceptionInfo(ex:Exception):Unit = {
	  log.error("Exception:" + ex.getMessage() + "root cause" + ex.getCause())
	}
	
	def onExceptionRequestHandlerResolved(cycle: RequestCycle , handler: IRequestHandler , exception: Exception):Unit = {} 
	def onUrlMapped(cycle: RequestCycle , handler: IRequestHandler , url: Url): Unit = {}
	def onRequestHandlerExecuted(cycle: RequestCycle , handler: IRequestHandler) = {} 
	def onRequestHandlerResolved(cycle: RequestCycle , handler: IRequestHandler) = {} 
	def onRequestHandlerScheduled(cycle: RequestCycle , handler: IRequestHandler) = {} 
	
	def setRootSession(session: RootSession) = {
		this.mySession = session
	}
}//end of class