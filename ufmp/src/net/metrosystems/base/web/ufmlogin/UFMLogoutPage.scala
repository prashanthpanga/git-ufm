package net.metrosystems.base.web.ufmlogin

import net.metrosystems.base.web.RootWebpage
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.component.panel.EmptyPanel
import net.metrosystems.base.util.UFMLogger.log
import java.util.Date
import org.apache.wicket.request.http.WebResponse
import org.apache.wicket.request.cycle.RequestCycle
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import javax.servlet.http.Cookie

class UFMLogoutPage(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
  log.info(s"${RootAppConstants.TRANS_BEGIN} User clicked on logout, process started")
  def pageCaption(): String = { " " }

  /** Yellow Panel and Button Panel */
  var yellowPanel = new EmptyPanel("yellowPanel")

  def buttonPanel = new EmptyPanel("buttonPanel")

  logOutPage()

  /**When click the log out, it automatically invalidate session*/
  def logOutPage() = {
    if (rootSession != null) {
      rootSession.rptMsg.isSessValid_=(false)
      log.info("User has been logged out at:" + new Date())

      rootSession.invalidate()  // Invalidate the session

    val response = RequestCycle.get().getResponse().asInstanceOf[WebResponse] // Clear session-related cookies (if any)

    // Create a new cookie with the same name and set its max age to 0 to delete it
        val sessionCookie = new Cookie("JSESSIONID", "")
        sessionCookie.setMaxAge(0) 
        sessionCookie.setPath("/")  
        sessionCookie.setHttpOnly(true) 
        sessionCookie.setSecure(true)   
        sessionCookie.setComment("SameSite=None")
        response.addCookie(sessionCookie)
       // response.flush()  

      if (RootApp.isLocal) {
            setResponsePage(classOf[UFMLoginPage], pageParameters)  // Redirect to login page locally
        } else {
            // Ensure app URL is clean and doesn't contain session info
            val cleanAppURL = rootSession.appURL.split(";")(0)  
            response.sendRedirect(cleanAppURL) 
        log.info("cleanAppURL :=: "+cleanAppURL)
        }
      log.info(s"${RootAppConstants.TRANS_END} User clicked on logout, process ended")
    }
  }

}	