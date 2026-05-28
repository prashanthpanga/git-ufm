package net.metrosystems.base.web.behavior

import org.apache.wicket.Session
import org.apache.wicket.protocol.http.servlet.ServletWebRequest
import org.apache.wicket.request.cycle.AbstractRequestCycleListener
import org.apache.wicket.request.cycle.RequestCycle
import net.metrosystems.base.web.session.RootSession
import org.slf4j.MDC
import javax.servlet.http.HttpServletRequest
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootAppConstants

/**
 * This Listener class listens the logging information
 * of user
 */
class LoggingRequestCycleListener extends AbstractRequestCycleListener {

  /**
   * This is starting point of every web request
   * here we are setting user info to MDC object
   * 1. USERID
   * 2. SESSIONID
   * 3. REQUESTID
   */
  override def onBeginRequest(cycle: RequestCycle) {
    var userid = RootAppConstants.USER_ID
    val session = Session.get().asInstanceOf[RootSession]
    if (session != null) {
      session.userId() match {
        case msg: String if (msg != null && msg != "") => userid = msg.trim()
        case _                                         => userid = RootAppConstants.USER_ID
      }
    }

    var sessionid = session.getId()
    if (sessionid == null) {
      session.bind()
      sessionid = session.getId()
    }
    /**
     * Here we're generating a random number
     * for requestID
     * 
     */
    var requestid = UFMUtils.getRandomNumber()

    MDC.put("userid", userid)
    MDC.put("sessionid", sessionid)
    MDC.put("requestid", requestid)

  } //end of onBeginRequest

  override def onEndRequest(cycle: RequestCycle) {
      MDC.remove("userid")
      MDC.remove("sessionid")
      MDC.remove("requestid")
  }

}