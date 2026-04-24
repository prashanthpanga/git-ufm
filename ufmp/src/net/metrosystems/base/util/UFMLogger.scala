package net.metrosystems.base.util

import java.io.{File, IOException}
import org.slf4j.{Logger => Slf4jLogger, LoggerFactory}
import org.slf4j.spi.{LocationAwareLogger => Slf4jLocationAwareLogger}
import org.slf4j.spi.LocationAwareLogger.{DEBUG_INT, ERROR_INT, INFO_INT, TRACE_INT, WARN_INT}
import com.weiglewilczek.slf4s.Logger
import ch.qos.logback.classic.LoggerContext
import ch.qos.logback.classic.joran.JoranConfigurator
import ch.qos.logback.core.joran.spi.JoranException
import ch.qos.logback.core.util.StatusPrinter
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants

object UFMLogger {

  val log = {
	namedLog("UFMLogger")
  }
  
  def namedLog(logName: String): UFMLogger = {
    /* This will return the first part of context as project name
     * this works if you have context as ufmp or ufmp/de/mgb/v1 
     * */
	val strArray = RootApp.context.split("/")
    val projName = RootApp.context.split("/")(0)

    var logFilePath = {
    if (RootApp.isLocal) 
      "C:\\Apps\\Ufmplus\\ws_25\\"
    else 
	  RootApp.jbossLogPath + "/" + strArray(0) + "/" + strArray(1) + "/" + strArray(2) + "/" + strArray(3).replaceAll("v", "") + "/"
    }
	
	var logFileName = {
    if (RootApp.isLocal) 
      "261002"
    else 
	  RootApp.context.replaceAll("/", "_")
    }
	
	println("From UFMLogger, LogFilePath: "+logFilePath + "     logFileName:" + logFileName)
    /*
     * The logPath & logFileName are system variables used in the configuration file
     * for logging i.e. logback.xml
     */
    System.setProperty("logPath", logFilePath)
	System.setProperty("logFileName", logFileName)
	
    val logbackXMLPath = { 
      if (RootApp.isLocal) 
        "C:\\APPS\\Ufmplus\\ws_25\\261002\\context\\WEB-INF\\classes\\conf"
      else 
    	  RootApp.jbossPath + "/" + RootApp.context + "/appconfig"
        //RootApp.oraclePath + "/" + RootApp.context + "/appconfig"
    }
    var lc: LoggerContext = null
    try {
      lc = LoggerFactory.getILoggerFactory().asInstanceOf[LoggerContext]
      println("config XML Path : " + logbackXMLPath)
      val configurator: JoranConfigurator = new JoranConfigurator()
      configurator.setContext(lc)
       
       /**
        * the context was probably already configured by default configuration
        * rules
        */
       lc.reset()
       // Prefer external file if present, otherwise try to load from classpath (conf/logback.xml).
       val externalFile = new File(logbackXMLPath, "logback.xml")
       if (externalFile.exists() && externalFile.isFile) {
         configurator.doConfigure(externalFile)
       } else {
         val resName = "conf/logback.xml"
         val is = Option(getClass.getClassLoader.getResourceAsStream(resName))
         is match {
           case Some(stream) =>
             try {
               configurator.doConfigure(stream)
             } finally {
               try { stream.close() } catch { case _: Throwable => }
             }
           case None =>
             // No external config found - leave default configuration in place and log the situation
             println("Could not find external logback.xml at: " + externalFile.getAbsolutePath + " and no " + resName + " on the classpath. Using default logging configuration.")
         }
       }
    } catch  {
        case je:JoranException => println(StatusPrinter.printInCaseOfErrorsOrWarnings(lc))
        case io:IOException => println(io.printStackTrace())
        case e:Exception => println(e.printStackTrace())
        case _:Throwable => println("Un Known ERROR!!!!!")
    }
    //create logger instance this is same as the name given in logback.xml
    //Logger("UFMLogger")
 
	  /**
	   * Creates a Logger with the given name.
	   * @param name The Logger's name. Must not be null!
	   */
	  def apply(name: String): UFMLogger = {
	    require(name != null, "loggerName must not be null!")
	    logger(LoggerFactory getLogger name)
	  }
	
	   def logger(slf4jLogger: Slf4jLogger): UFMLogger = slf4jLogger match {
	    case locationAwareLogger: Slf4jLocationAwareLogger =>
	      new DefaultLocationAwareLogger(locationAwareLogger)
	    case _ =>
	      new DefaultLogger(slf4jLogger)
	  }
	
	  apply(logName)
  }
}   
trait LocationAwareLogger extends UFMLogger {
  import Slf4jLocationAwareLogger.{ERROR_INT, WARN_INT, INFO_INT, DEBUG_INT, TRACE_INT}

  override protected val slf4jLogger: Slf4jLocationAwareLogger

  /**
   * Get the wrapper class name for detection of the stackframe of the user code calling into the log framework.
   * @return The fully qualified class name of the outermost logger wrapper class.
   */
  protected val wrapperClassName: String

  override def error(msg: => String) {
    if (slf4jLogger.isErrorEnabled) log(ERROR_INT, (msg.startsWith(RootAppConstants.TRANS_BEGIN) || msg.startsWith(RootAppConstants.TRANS_END)) match {
      case true  => msg
      case false => RootAppConstants.TRANS_ST + " " + msg
    })
    // if (slf4jLogger.isErrorEnabled) log(ERROR_INT, msg)
  }

  override def error(msg: => String, t: Throwable) {
    if (slf4jLogger.isErrorEnabled) log(ERROR_INT, msg, t)
  }

  override def warn(msg: => String) {
    if (slf4jLogger.isWarnEnabled) log(WARN_INT, (msg.startsWith(RootAppConstants.TRANS_BEGIN) || msg.startsWith(RootAppConstants.TRANS_END)) match {
      case true  => msg
      case false => RootAppConstants.TRANS_ST + " " + msg
    })
    // if (slf4jLogger.isWarnEnabled) log(WARN_INT, msg)
  }

  override def warn(msg: => String, t: Throwable) {
    if (slf4jLogger.isWarnEnabled) log(WARN_INT, msg, t)
  }

  override def info(msg: => String) {
    if (slf4jLogger.isInfoEnabled) log(INFO_INT, (msg.startsWith(RootAppConstants.TRANS_BEGIN) || msg.startsWith(RootAppConstants.TRANS_END)) match {
      case true  => msg
      case false => RootAppConstants.TRANS_ST + " " + msg
    })
    // if (slf4jLogger.isInfoEnabled) log(INFO_INT, msg)
  }

  override def info(msg: => String, t: Throwable) {
    if (slf4jLogger.isInfoEnabled) log(INFO_INT, msg, t)
  }

  override def debug(msg: => String) {
    if (slf4jLogger.isDebugEnabled) log(DEBUG_INT, (msg.startsWith(RootAppConstants.TRANS_BEGIN) || msg.startsWith(RootAppConstants.TRANS_END)) match {
      case true  => msg
      case false => RootAppConstants.TRANS_ST + " " + msg
    })
    // if (slf4jLogger.isDebugEnabled) log(DEBUG_INT, msg)
  }

  override def debug(msg: => String, t: Throwable) {
    if (slf4jLogger.isDebugEnabled) log(DEBUG_INT, msg, t)
  }

  override def trace(msg: => String) {
    if (slf4jLogger.isTraceEnabled) log(TRACE_INT, (msg.startsWith(RootAppConstants.TRANS_BEGIN) || msg.startsWith(RootAppConstants.TRANS_END)) match {
      case true  => msg
      case false => RootAppConstants.TRANS_ST + " " + msg
    })
    // if (slf4jLogger.isTraceEnabled) log(TRACE_INT, msg)
  }

  override def trace(msg: => String, t: Throwable) {
    if (slf4jLogger.isTraceEnabled) log(TRACE_INT, msg, t)
  }

  private final def log(level: Int, msg: String, throwable: Throwable = null) {
	//setUser()
    slf4jLogger.log(null, wrapperClassName, level, msg, null, throwable)
  }
}

private[util] final class DefaultLogger(override protected val slf4jLogger: Slf4jLogger) extends UFMLogger

private[util] object DefaultLocationAwareLogger {
  private val WrapperClassName = classOf[DefaultLocationAwareLogger].getName
}

private[util] final class DefaultLocationAwareLogger(override protected val slf4jLogger: Slf4jLocationAwareLogger)
    extends LocationAwareLogger {
  override protected val wrapperClassName = DefaultLocationAwareLogger.WrapperClassName
}


trait UFMLogger extends Logger {
    /**
   * The name of this Logger.
   */
  override lazy val name = slf4jLogger.getName

  /**
   * The wrapped SLF4J Logger.
   */
  override protected val slf4jLogger: Slf4jLogger 

  /**   
   * Get the user name from user session.
   * and put the value to MDC   
   */
//!!!!!!!!HINT!!!!!!! Session.get always tries to create a new session in oc4j
// So the below logic is moved to RootSession where the MDC will be set with
// user logged in.  
//   def setUser():Unit = {
//    try {
//	    val userid = Session.get().asInstanceOf[RootSession].userId
//	    if(userid != null || userid == "")
//	    	MDC.put("userid", userid)
//	    else
//	      MDC.put("userid", "unknown")
//    }catch  {
//        case _ => MDC.put("userid", "unknown")
//    }
//  }
}


