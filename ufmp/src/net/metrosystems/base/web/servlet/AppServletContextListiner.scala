package net.metrosystems.base.web.servlet

import javax.servlet.ServletContextEvent
import javax.servlet.ServletContextListener
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log


class AppServletContextListiner extends ServletContextListener {
  
  override def contextDestroyed(arg0:ServletContextEvent) {
    //Shutdown the ActorSystem
    log.info("Auto Export Job status reset done")
    RootApp.glue.updateAutoExpStatus(0)
    log.info("Shutting down Akka System...")
    RootApp.system.shutdown()
    }
  
  override def contextInitialized(arg0:ServletContextEvent) {
    
  } 

}