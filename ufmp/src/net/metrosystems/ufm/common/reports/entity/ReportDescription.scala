package net.metrosystems.ufm.common.reports.entity

import net.metrosystems.base.web.{ RootApp, RootAppConstants, RootWebpage }
import net.metrosystems.base.util.{ StateChange, StateChangeType }
import java.util.{ Calendar, TimeZone }
import java.io.File
import scala.annotation.serializable
import scala.collection.immutable.HashMap
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.reports.Reports

/**Report Description for StateChange*/

@serializable
case class ReportDescription(var userId: String) extends StateChange {
  var _fileName = ""
  var _reportName = ""
  var _downloadName = ""
  var _mimeType = ""
  var _status = ""
  var _runCount = 0

  var _props = HashMap[String, Any]()
  var _user = userId
  var _messages = List[String]()
  var _executionTime: Long = 1
  var _mainScreen: Option[RootWebpage] = None
  var _isLnk = false
  var _parentView = ""

  def getExecutionTimeSec = String.valueOf(executionTime / 1000)

  def fileName = _fileName
  def fileName_=(fName: String): Unit = {
    _fileName = fName
  }

  def reportName = _reportName
  def reportName_=(rName: String): Unit = {
    _reportName = rName
  }

  def downloadName = _downloadName
  def downloadName_=(dName: String): Unit = {
    _downloadName = dName
  }

  def mimeType = _mimeType
  def mimeType_=(mType: String): Unit = {
    _mimeType = mType
  }

  def status = _status
  def status_=(status: String): Unit = {
    _status = status
  }

  def runCount = _runCount
  def runCount_=(rCount: Int): Unit = {
    _runCount = rCount
  }

  def props = _props
  def props_=(props: HashMap[String, Any]): Unit = {
    _props = props
  }

  def addProp(key: String, value: Any): Unit = {
    _props.+=(key -> value)
  }

  def removeProp(key: String): Unit = {
    _props.-=(key)
  }

  def user = _user
  def user_=(user: String): Unit = {
    _user = user
  }

  def messages = _messages
  def messages_=(msgs: List[String]): Unit = {
    _messages = msgs
  }

  def executionTime = _executionTime
  def executionTime_=(execTime: Long): Unit = {
    _executionTime = execTime
  }

  def mainScreen = _mainScreen match {
  case Some(x) => _mainScreen.get
  case _ => null
 }
  def mainScreen_=(ms: Option[RootWebpage]): Unit = {
    _mainScreen = ms
  }

  def isLnk = _isLnk
  def isLnk_=(lnk: Boolean): Unit = {
    _isLnk = lnk
  }

  def parentView = _parentView
  def parentView_=(view: String): Unit = {
    _parentView = view
  }

  /**  Report is the RunningState*/

  def isRunning(): Boolean = _status.equals(RootAppConstants.STATUS_RUNNING)

  /** Report is the Waiting State*/

  def isWaiting(): Boolean = _status.equals(RootAppConstants.STATUS_PENDING)

  /**  Report is the Downloaded state*/
  def isDownloaded(): Boolean = _status.equals(RootAppConstants.STATUS_DOWNLOADED)

  /**  Report is the nothing state*/

  def isNone(): Boolean = _status.equals(RootAppConstants.STATUS_NONE)

  /**Report status is failed*/

  def isFailed(): Boolean = _status.equals(RootAppConstants.STATUS_FAILED)

  /**
   * This method will check is query data fetched or not 
   */
  def isDataFetched(): Boolean = _status.equals(RootAppConstants.STATUS_REPORT_DATA_FETCHED)

  /**Report is Genarated*/

  def isGenerated(): Boolean = _status.equals(RootAppConstants.STATUS_FINISHED)

  /**Report is the running*/
  def runReport(): Unit = {
    status_=(RootAppConstants.STATUS_RUNNING)
    _runCount += 1
    var msg = ""
    try {
      msg = new Reports(this).prepareReport()
      if (msg == null || msg.trim().equals("")) {
        status_=(RootAppConstants.STATUS_FINISHED)
        isLnk_=(true)
      } else {
        status_=(RootAppConstants.STATUS_NONE)
        messages.+(msg)
      }
    } catch {
      case e: Exception =>
        _status = RootAppConstants.STATUS_FAILED
        isLnk_=(false)
        log.error("Error in RunReport call due to" ,e)
    }
  }

  /**  Initialization for Report Description with  ReportName+Extention*/

  def onInitialize(prefix: String, extension: String, rptTyp: String, dcNo: Int = 0,supNo:String="") {
    val localTime = Calendar.getInstance(TimeZone.getTimeZone(RootApp.timeZone)).getTime()
    val timeStamp = "h" + localTime.getHours().toString() + "-" + localTime.getMinutes().toString() + "-" + localTime.getSeconds().toString()
    val identifier = String.valueOf(Calendar.getInstance().getTimeInMillis())

    status_=(RootAppConstants.STATUS_PENDING)
    fileName_=(buildFilename(prefix, identifier, extension,supNo))
    reportName_=(buildReportName(rptTyp, timeStamp, dcNo,supNo))
    downloadName_=(reportName + extension)
  }

  /** Initialization for SupplierCommunication FileName with extension*/
  def onInitialize4Sc(prefix: String, extension: String,supNo:String="") {
    val identifier = String.valueOf(Calendar.getInstance().getTimeInMillis())
    status_=(RootAppConstants.STATUS_PENDING)
    fileName_=(buildFilename(prefix, identifier, extension,supNo))
  }

  /**Build FileName with ExtentionFile*/
  def buildFilename(prefix: String, identifier: String, extension: String,supNo:String="") = getFileDir + File.separator + prefix.toLowerCase() + "_" + userId + "_" + identifier.toLowerCase()+"_"+supNo + extension

  /**Build Report FileName with time stamp*/
  def buildReportName(rptTyp: String, timeStamp: String, dcNo: Int,supNo:String="") = rptTyp match {
    case RootAppConstants.REPORT_TYPE_SOQ => if (dcNo != 0) rptTyp + "_" + dcNo + "_" + timeStamp else rptTyp + "_" + timeStamp+"_"+supNo
    case _ => rptTyp + "_" + timeStamp
  }

  def getFileDir(): String = {
    val f: File = RootApp.isLocal match {
      case true => new File(RootAppConstants.REPORT_GEN_LOCATION + "\\reports")
      case false => if (RootApp.tempDir != null && !RootApp.tempDir.equalsIgnoreCase("PathNotFound")) new File(RootApp.tempDir + File.separator + "reports") else new File(File.separator + "reports")
    }
    try {
      if (!f.exists()) f.mkdirs()
    } catch {
      case e: Exception => log.error("Error creating filedir")
    }
    f.toString()
  }

}