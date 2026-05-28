package net.metrosystems.ufm.common.reports

import akka.actor.{ ActorSystem, Props, Scheduler, Actor }
import net.metrosystems.base.web.{ RootWebpage, RootApp }
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import scala.concurrent._
import scala.concurrent.duration._
import ExecutionContext.Implicits.global
import net.metrosystems.ufm.common.reports.entity.ReportDescription
import net.metrosystems.base.util.UFMLogger.log
import java.util.Date

/**
 * Actor(Threading) system for report creations(run every 30 seconds)
 */
@serializable
object ReportProxy {
  //val actSystem = ActorSystem("system")
  // val timerActor = RootApp.system.actorOf(Props[TimerActor], name = "actor")
  //Temporary removing of the scheduler
  // RootApp.system.scheduler.schedule(0 seconds, 30 seconds, timerActor, ReportMsg()) 

  //val rp = new ReportProxy()

  val userReports = ListBuffer[ReportDescription]()
}

/**Create ReportProxy for ReportDescription*/
@serializable
class ReportProxy {

  /**  It is checking Report is existing or not but now it is not using*/
  def isAnyReportExist(): Unit = {
    log.debug("Method call of isAnyReportExist")
    ReportProxy.userReports.isEmpty match {
      case true => log.debug("No report is found")
      case false => runningReport()
    }
  }

  /**  Running report Description*/
  def runningReport(): Unit = {
    val runningList = ReportProxy.userReports.filter(_.isRunning)
    val rdToDisplay = ReportProxy.userReports.filterNot(ele => ele.isDownloaded ||  ele.isNone )
    ReportProxy.userReports.clear; ReportProxy.userReports.appendAll(rdToDisplay)
    log.debug("Running Report description :" + ReportProxy.userReports.size)

    if (runningList.isEmpty) {
      ReportProxy.userReports.foreach(ele => {
        log.debug("Status of the report description :" + ele.status)
        if (!ele.isGenerated && !ele.isRunning() && ele.runCount < 3 && !ele.isFailed() && !ele.isDataFetched) {
          val start = new Date()
          ele.runReport()
          val stop = new Date()
          ele.executionTime_=(stop.getTime() - start.getTime())
        }
      })
    }
  }

  /**Add the report object to the list*/
  def addReportDescription(rd: ReportDescription): String = {
    val rwp = rd.mainScreen
    var repMsg = ReportProxy.userReports.filter(ele => ele.reportName.equals(rd.reportName) & ele.mimeType.equals(rd.mimeType)).isEmpty match {
      case true => { ReportProxy.userReports.append(rd); rwp.getKeyVal("info_report_begining") + rd.reportName + rwp.getKeyVal("info_report_started") }
      case false => rwp.getKeyVal("info_report_begining") + rd.reportName + rwp.getKeyVal("info_report_already_started")
    }
    log.debug("Current ReportDescription list size :" + ReportProxy.userReports.size)
    repMsg
  }
  
    /**Add the report object to the list*/
  def addReportDescriptionForFileUpload(rd: ReportDescription): String = {
    val proLoader = ResourceLoader
    var repMsg = ReportProxy.userReports.filter(ele => ele.reportName.equals(rd.reportName) & ele.mimeType.equals(rd.mimeType)).isEmpty match {
       case true => { ReportProxy.userReports.append(rd); proLoader.getKeyVal("info_report_begining") + rd.reportName + proLoader.getKeyVal("info_report_started") }
      case false => proLoader.getKeyVal("info_report_begining") + rd.reportName + proLoader.getKeyVal("info_report_already_started")
    }
    log.debug("Current ReportDescription list size :" + ReportProxy.userReports.size)
    repMsg
  }
}
@serializable
class TimerActor(rp: ReportProxy) extends Actor {
  def receive = {
    case x: ReportMsg => {
      try {
        if (x.isSessValid) {
          //rp.isAnyReportExist()
          log.debug("Method call of isAnyReportExist")
          ReportProxy.userReports.isEmpty match {
            case true => log.debug("No report is found")
            case false => rp.runningReport()
          }
        } else {
          context.stop(self)
          context.system.shutdown()
          log.info("Actor system has been shut down")
        }
      } catch {
        case e: Exception => {
          log.error("Actor communication is failed due to" , e)
        }
      }
    }
  }
}

case class ReportMsg(var isSessValid: Boolean = true)
 
 