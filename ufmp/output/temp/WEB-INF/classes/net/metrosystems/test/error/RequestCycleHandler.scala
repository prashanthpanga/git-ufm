
package net.metrosystems.test.error

import java.lang.Override

import org.apache.wicket.WicketRuntimeException
import org.apache.wicket.protocol.http.PageExpiredException
import org.apache.wicket.request.{IRequestCycle, IRequestHandler, Url}
import org.apache.wicket.request.cycle.{IRequestCycleListener, RequestCycle}
import org.apache.wicket.request.http.WebResponse

import net.metrosystems.base.util.UFMLogger.log

/* Class to handle request cycle listener methods */
class RequestCycleHandler extends IRequestCycleListener {			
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
				log.debug("Message: " + ex.getMessage()) 
				log.debug("Class: " + ex.getClass())
			}			
			@Override 
      def detach(requestCycle: IRequestCycle ): Unit = {
				log.debug("This is detach method of onException" + ex)
			} 
		}
		
		try {
			log.debug("Exception:" + ex)			
			/* Get the web response */
			var response = cycle.getResponse().asInstanceOf[WebResponse]
			if (ex.isInstanceOf[PageExpiredException]) {
				log.debug("Show PageExpiredException respective page")
				response.sendRedirect("./net.metrosystems.test.error.page.PageExpiredError")
			} else if (ex.isInstanceOf[WicketRuntimeException]) {
				log.debug("Show WicketRuntimeException respective page")
				response.sendRedirect("./net.metrosystems.test.error.page.InternalErrorPage")
			} else {
				log.debug("Show related error page")
				response.sendRedirect("./net.metrosystems.test.error.page.AccessDeniedError")
			}			
		} catch {
			case e: Exception => { 
				log.error("Unable to show error page:" , e)
				log.error("       Source Exception is:" , ex)
			}
		}//end of exception check.		
		
		irh
	}//end of onException
	
	def onExceptionRequestHandlerResolved(cycle: RequestCycle , handler: IRequestHandler , exception: Exception):Unit = {} 
	def onUrlMapped(cycle: RequestCycle , handler: IRequestHandler , url: Url): Unit = {}
	def onRequestHandlerExecuted(cycle: RequestCycle , handler: IRequestHandler) = {} 
	def onRequestHandlerResolved(cycle: RequestCycle , handler: IRequestHandler) = {} 
	def onRequestHandlerScheduled(cycle: RequestCycle , handler: IRequestHandler) = {} 
}//end of class