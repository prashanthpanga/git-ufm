package net.metrosystems.base.util

import java.text.SimpleDateFormat
import java.util.Calendar
import java.util.Date
import java.text.ParseException
import java.util.concurrent.TimeUnit
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.web.RootApp
import java.util.TimeZone
import scala.collection.mutable.ListBuffer

object DateUtil {

  val MAX_DATE = "01.01.2949"
  val dayInMillSec = 24 * 60 * 60 * 1000
  //val df = RootApp.dateFormat IM22102762  changes
  
  val df = new SimpleDateFormat("dd.MM.yyyy")
  val dfRev= new SimpleDateFormat("yyyy.mm.dd")
  //Get the current date
  def today = synchronized{df.parse(df.format(new Date()))}
  val infiniteUtilDate = df.parse(MAX_DATE)
  val infiniteSqlDate = toSqlDate(infiniteUtilDate)
  val dateFormatWithDay = new SimpleDateFormat("EEE.dd.MM")

  /**
   * Get the current date with time part set to zero that can be used as cut-off-date e.g.
   * in WHERE clause AND cutoffDate BETWEEN osa2.orderScheme.validFrom AND osa2.orderScheme.validTo
   * where cutoffDate can be TRUNC(SYSDATE)
   * @return current date such as 09.06.2008 00:00:00
   */
  def getCutOffDate(): java.sql.Date = {
    toSqlDate(getShiftedDay(new Date(), 0))
  } //end of getCutOffDate

  /**
   * Get the current date
   */
  def getCurrentDate(): java.sql.Date = {
    var cal = Calendar.getInstance()
    cal.setTime(new Date())
    val dt = cal.getTime()
    new java.sql.Date(dt.getTime())
    //log.debug("This is sql Date:" + sqlDt)    
  } //end of getCutOffDate 

  /**
   * To know whether the given dates are consecutive ((d1 + 1) == d2) or not
   */
  def isConsequenceExists(d1: Date, d2: Date): Boolean = {
    var result = false
    //    if (d1 != null && d2 != null) result = isSameDay(getNextDayDate(d1), d2)
    if (d1 != null && d2 != null) result = getNextDayDate(d1).compareTo(d2) == 0
    result
  }

  /**
   * To check the dates which are on the same day or not
   * @param d1
   * @param d2
   * @return true or false
   */
  def isSameDay(d1: Date, d2: Date): Boolean = {
    if (d1 == null && d2 == null) {
      true
    } else if (d1 == null || d2 == null) {
      false
    } else {
      var cal1 = Calendar.getInstance()
      cal1.setTime(d1)
      var cal2 = Calendar.getInstance()
      cal2.setTime(d2)
      isSameDay(cal1, cal2);
    }
  }

  /**
   * To check the Calendars which are on the same day or not
   *
   * @param cal1
   * @param cal2
   * @return true or false
   */
  def isSameDay(cal1: Calendar, cal2: Calendar): Boolean = {
    if (cal1 == null && cal2 == null) {
      true
    } else if (cal1 == null || cal2 == null) {
      false
    } else {
      if (cal1.get(Calendar.DAY_OF_YEAR) == cal2.get(Calendar.DAY_OF_YEAR)
        && cal1.get(Calendar.YEAR) == cal2.get(Calendar.YEAR)) {
        true
      } else {
        false
      }
    }
  } //end of isSameDay 

  def atEndOfDay(date: Date): Date = {
    val calendar = Calendar.getInstance();
    calendar.setTime(date);
    calendar.set(Calendar.HOUR_OF_DAY, 23);
    calendar.set(Calendar.MINUTE, 29);
    calendar.set(Calendar.SECOND, 59);
    calendar.set(Calendar.MILLISECOND, 999);
    return calendar.getTime();
  }

  /**
   * Removes time information from the Calendar instance.
   * Does not return a new instance. It modifies the parameter
   */
  def removeTime(calendar: Calendar) = {
    calendar.set(Calendar.HOUR_OF_DAY, 0);
    calendar.set(Calendar.MINUTE, 0);
    calendar.set(Calendar.SECOND, 0);
    calendar.set(Calendar.MILLISECOND, 0);
  }
  
  //  /**
  //   * To get the next day date of the calendar.
  //   */
  //  def getNextDayDate(): Date = {
  //    getShiftedDay(new Date(), 1)
  //  }

  /**
   * To get the next day date of the calendar.
   */
  def getNextDayDate(dt: java.util.Date = new Date()): Date = {
    getShiftedDay(dt, 1)
  }

  /**
   * To get the next day date of the calendar.
   */
  def getPriviousDayDate(dt: java.util.Date): Date = {
    getShiftedDay(dt, -1)
  }
  
  /**
   * To get the util date object by taking the date string object in dd.MM.yyyy format.
   */
  def getDate(dtStr: String): java.util.Date = {
    //    var dtResult = new Date()
    //    try {
    if (dtStr == null || dtStr.trim().equals("")) {
      new Date()
    } else {
      dateFormat.parse(dtStr)
    }
    //    } catch {
    //      case e: Exception => e.printStackTrace()
    //    }
    //    dtResult
  } //end of getDate
  
  /**
   * To get the util date object by taking the date string object in dd.MM.yyyy format.
   */
  def getSyncDate(dtStr: String,newDateFormat: SimpleDateFormat): java.util.Date = {
    //    var dtResult = new Date()
    //    try {
    if (dtStr == null || dtStr.trim().equals("")) {
      new Date()
    } else {
      newDateFormat.parse(dtStr)
    }
    //    } catch {
    //      case e: Exception => e.printStackTrace()
    //    }
    //    dtResult
  } //end of getSyncDate

  def formatDate(dt: java.util.Date): String = {
    var dtResult = ""
    try {
      if (dt != null) {
        dtResult = dateFormat.format(dt)
      }
    } catch {
      case e: Exception => e.printStackTrace()
    }
    dtResult
  } //parseDate
  
    def formatDateRev(dt: java.util.Date): String = {
    var dtResult = ""
    try {
      if (dt != null) {
        dtResult = dateFormatRev.format(dt)
      }
    } catch {
      case e: Exception => e.printStackTrace()
    }
    dtResult
  } //parseDate


  def formatDateTime(dt: java.util.Date): String = {
    var dtResult = ""
    try {
      if (dt != null) {
        dtResult = dateTimeFormat.format(dt)
      }
    } catch {
      case e: Exception => e.printStackTrace()
    }
    dtResult
  } //parseDate

  /**
   * @tobedone the date format is hard coded here, this should be coming form RootSession,
   * as the format is centralized
   */
  def dateFormat = {
    df
  }
  
  def newDateFormat = {
    new SimpleDateFormat("dd.MM.yyyy")
  }
  
def dateFormatRev = {
    dfRev
  }
  /**
   * using the centralized date format from RootApp
   */
  def dateTimeFormat = {
    RootApp.dateTimeFormat
  }

  /**
   * using the centralized date format synchronized
   */
  def dateTimeFormatAutoExport = synchronized{
     new SimpleDateFormat("dd.MM.yyyy HH:mm")
   }
  
  /**
   * To get the given date in dd-Mon-yyyy format, by taking the util date
   */
  def getQueryDate(dt: java.util.Date): String = {
    var dtResult = ""
    try {
      if (dt != null) {
        dtResult = queryDateFormat.format(dt)
      }
    } catch {
      case e: Exception => e.printStackTrace()
    }
    dtResult
  } //end of queryDateFormat

  /**
   * To get the given date in dd.MM.yyyy format, by taking the util date
   */
  def getDisplayDate(dt: java.util.Date): String = {
    var dtResult = ""
    try {
      if (dt != null) {
        dtResult = dateFormat.format(dt)
      }
    } catch {
      case e: Exception => e.printStackTrace()
    }
    dtResult
  } //end of queryDateFormat

  def getDisplayDate(dt: java.util.Date, pattern: String): String = {
    if (dt == null)
      ""
    else {
      val df = new SimpleDateFormat(pattern)
      df.format(dt)
    }
  } //end of queryDateFormat
  /**
   * To get the given date in dd-Mon-yyyy format, by taking dd.MM.yyyy date string
   */
  def getQueryDate(dtStr: String): String = {
    var dtResult = ""
    try {
      dtResult = getQueryDate(getDate(dtStr))
    } catch {
      case e: Exception => e.printStackTrace()
    }
    dtResult
  } //end of queryDateFormat

  /**
   * To get the date format, which is generally supported in queries
   */
  def queryDateFormat = {
    new SimpleDateFormat("dd-MMM-yyyy")
  }

  /**
   * Converting util date into sql date
   */
  def toSqlDate(dt: java.util.Date = new Date()): java.sql.Date = {
    new java.sql.Date(dt.getTime())
  }
  
  /**
   * Converting util date into sql date
   */
  def toSqlDateSync(dt: java.util.Date = new Date()): java.sql.Date = synchronized {
    new java.sql.Date(dt.getTime())
  }

  /**
   * Converting string date to sql date
   */
  def toSqlDate(dt: String): java.sql.Date = {
    toSqlDate(getDate(dt))
  }

  /**
   * Converting  sql date into util date
   */
  def toUtilDate(dt: java.sql.Date): java.util.Date = {
    new java.util.Date(dt.getTime())
  }
  
  /**
   * Converting string date to sql date
   */
  def toSqlDateSync(dt: String): java.sql.Date = synchronized {
    val df = new SimpleDateFormat("dd.MM.yyyy")
    toSqlDate(getSyncDate(dt,df))
  }

  /**
   * To check whether given date is current date or not
   */
  def isCurrentDate(dateToCheck: Date) = {
    val today = dateFormat.parse(dateFormat.format(new Date()))
    if (dateToCheck.compareTo(today) == 0) true else false
  }

  /**
   * To check whether given date is current date or not
   */
  def isHistoryDate(dateToCheck: Date) = {
    val today = dateFormat.parse(dateFormat.format(new Date()))
    if (dateToCheck.compareTo(today) < 0) true else false
  }
  
  /**
   * To check whether given date is current date or not
   */
  def isCurrDateMinus30(dateToCheck: Date) = {
    val today = new SimpleDateFormat("dd.MM.yyyy").parse(dateFormat.format(new Date()))
    if (dateToCheck.compareTo(getShiftedDay(today, -30)) < 0) true else false
  }
  /*
   * To get currentLocaleTime with seconds
   * */
  def getCurrentLocaleTime(timeFormat:SimpleDateFormat = new SimpleDateFormat("HH:mm:ss")): String = {
    val dateTimewithSesFormat = new SimpleDateFormat("dd.MM.yyyy HH:mm:ss")
    val date = dateTimewithSesFormat.format(new Date())
    getLocalDateTime(date,timeFormat, true)
  }
  

  /**
   * To know whether the given util date is Sunday or not
   */
  def isSunday(date: Date): Boolean = {
    isSunday(toSqlDate(date))
  }

  /**
   * To know whether the given sql date is Sunday or not
   */
  def isSunday(date: java.sql.Date): Boolean = if (date != null) (getDayForDate(date) == Calendar.SUNDAY) else false
  /**
   * To know whether the given util date is Saturday or not
   */
  def isSaturday(date: Date): Boolean = {
    isSaturday(toSqlDate(date))
  }

  /**
   * To know whether the given sql date is Saturday or not
   */
  def isSaturday(date: java.sql.Date): Boolean = if (date != null) (getDayForDate(date) == Calendar.SATURDAY ) else false


  /**
   * To get the required day date
   *
   *
   */
  def getRequiredDayDate(dt: java.sql.Date, leadTime: Int): java.sql.Date = toSqlDate(getShiftedDay(dt, leadTime))

  /**
   * returns the difference between two days in a calendar
   */
  def daysBetween(startDate: java.util.Date, endDate: java.util.Date): Int = {

    val calFrom = Calendar.getInstance()
    calFrom.setTime(startDate)
    val calUntil = Calendar.getInstance()
    calUntil.setTime(endDate)

    var date: Calendar = calFrom.clone().asInstanceOf[Calendar]
    var daysBetween: Int = 0
    while (date.before(calUntil)) {
      date.add(Calendar.DAY_OF_MONTH, 1);
      daysBetween += 1
    }
    daysBetween

  } // end of daysBetween- 

     def getRequiredDate(addDays:Int): java.sql.Date = {
    toSqlDate(getShiftedDay(new Date(), addDays))
  } //end of getRequiredDate 

  /**
   * Convert the java.util.Date to java.sql.Timestamp.
   * @param utilDate the time.
   * @return the converted time.
   */
  def utilDateToSqlTimestamp(utilDate: java.util.Date = new Date()): java.sql.Timestamp = {
    new java.sql.Timestamp(utilDate.getTime())
  } // end of utilDateToSqlTimestamp

  /**
   * To get the util date object by taking the date string object in dd.MM.yyyy format.
   */
  def getDateOption(dtStr: String): Option[java.util.Date] = {
    var dtResult: Option[java.util.Date] = None
    try {
      if (dtStr != null && !(dtStr.trim().equals(""))) {
        dtResult = Some(dateFormat.parse(dtStr))
      }
    } catch {
      case e: Exception => e.printStackTrace()
    }

    dtResult
  } //end of getDate

  def isInfiniteSqlDate(dt: java.sql.Date): Boolean = {
    var isInfiniteDate = false;
    if (dt != null && dt.compareTo(infiniteSqlDate) == 0) { isInfiniteDate = true }
    isInfiniteDate
  } //end of isInfiniteSqlDate

  def isInfiniteUtilDate(dt: java.util.Date): Boolean = {
    var isInfiniteDate = false;
    if (dt != null && dt.compareTo(infiniteSqlDate) == 0) { isInfiniteDate = true }
    isInfiniteDate
  } //end of isInfiniteSqlDate

  def isFutureDate(dt: java.util.Date): Boolean = {
    var result = false
    if (dt != null && dt.compareTo(today) > 0) result = true
    result
  }

  def isPastDate(dt: java.util.Date): Boolean = {
    var result = false
    if (dt != null && dt.compareTo(today) < 0) result = true
    result
  }

  /**
   * adds given no of days to a given day
   * Have in mind that time of given day will also be used on shifted day!
   */
  def getShiftedDay(date: java.util.Date, addDays: Int): java.util.Date = {
    var cal = Calendar.getInstance();
    cal.setTime(date);
    cal.set(Calendar.HOUR_OF_DAY, 0);
    cal.set(Calendar.MINUTE, 0);
    cal.set(Calendar.SECOND, 0);
    cal.set(Calendar.MILLISECOND, 0);
    cal.add(Calendar.DATE, addDays);

   cal.getTime()
  }

  /**
   * returns Day as int for a  given date
   * VALUES are 1 to 7; 1 = Sun
   * !!! ATTENTION - it is NOT 0 terminated!
   */
  def getDayForDate(date: java.util.Date): Int = {
    if (date != null) {
      var cal = Calendar.getInstance();
      cal.setTime(date);
      cal.get(Calendar.DAY_OF_WEEK)
    } else throw new Exception("DateWasNull- so I cannot calculate any day of week ... ")
  }
  
 

  
  /**
   * To get the week of the year
   */
  
  def getCurrWeekOftheYear(date: java.util.Date): Int = {
    if (date != null) {
      var cal = Calendar.getInstance();
      cal.setMinimalDaysInFirstWeek(7) 
      cal.setTime(date);
      cal.get(Calendar.WEEK_OF_YEAR)
    } else throw new Exception("DateWasNull- so I cannot calculate any day of week ... ")
  }
  
  /**
   * To get the time format
   */
  def timeFormat = {
    new SimpleDateFormat("HH:mm:ss")
  }
  
 /**
   * To get the time format
   */
  def timeFormatAutoExport = synchronized {
    new SimpleDateFormat("HH:mm:ss")
  }
  /**
   * To get the date  and time format.
   */
  def dateTimewithSesFormat = {
    new SimpleDateFormat("yyyy-MM-dd HH:mm:ss")
  }
  
  /**
   * To get the date  and time format.
   */
  def dateTimewithSecsFormat = {
    new SimpleDateFormat("dd.MM.yyyy HH:mm:ss")
  }
  
  /**
   * To get the date  and time format.
   */
  def dateTimewithSecsFormatAutoExport = synchronized{
    new SimpleDateFormat("dd.MM.yyyy HH:mm:ss")
  }

  /**
   * Take the string, this string comes form data base and give the time.
   *
   * @param dt
   * @return
   */
  def getDisplayTime(dt: String): String = {
    var dtResult = ""
    try {
      dtResult = timeFormat.format(dateTimewithSesFormat.parse(dt))
    } catch {
      case e: Exception => e.printStackTrace()
    }
    dtResult
  }
  def before(d1: Date, d2: Date): Boolean = {
    if (d1 != null && d2 != null) {
      val cal1 = Calendar.getInstance()
      val cal2 = Calendar.getInstance()
      cal1.setTime(d1)

      before(cal1, cal2)
    }
    false
  }

  def before(d1: Calendar, d2: Calendar): Boolean = {
    if (d1 == null && d2 == null) false
    else if (d1 == null || d2 == null) false
    else {
      if (d1.get(Calendar.YEAR) < d2.get(Calendar.YEAR)) true
      else if (d1.get(Calendar.YEAR) == d2.get(Calendar.YEAR)) {
        if (d1.get(Calendar.MONTH) < d2.get(Calendar.MONTH)) true
        else if (d1.get(Calendar.MONTH) == d2.get(Calendar.MONTH)) {
          if (d1.get(Calendar.DATE) < d2.get(Calendar.DATE)) true
        }
      }
      false
    }
  }

  def isGapless(date1: Date, date2: Date): Boolean = {
    val cal1 = Calendar.getInstance()
    cal1.setTime(date1)
    val cal2 = Calendar.getInstance()
    cal2.setTime(date2)

    if (cal1.get(Calendar.YEAR) == cal2.get(Calendar.YEAR) && cal1.get(Calendar.DAY_OF_YEAR) + 1 == cal2.get(Calendar.DAY_OF_YEAR)) true
    else if (cal1.get(Calendar.YEAR) + 1 == cal2.get(Calendar.YEAR)) {
      if ((cal1.getActualMaximum(Calendar.DAY_OF_YEAR) == 366 && cal1.get(Calendar.DAY_OF_YEAR) == cal2.get(Calendar.DAY_OF_YEAR) + 365)
        || (cal1.getActualMaximum(Calendar.DAY_OF_YEAR) == 365
          && cal1.get(Calendar.DAY_OF_YEAR) == cal2.get(Calendar.DAY_OF_YEAR) + 364))  true else false
    } else false
    }

  def dbDateFormat = {
    new SimpleDateFormat("yyyy-MM-dd")
  }
  
  def calLeadtimeCorrDelDate(considerSunDay4LeadTmeCorr: Boolean, BBXDCorrLeadTime: Option[Int], delday: Date): Date = {
    var correctedDeliveryDate = getShiftedDay(delday, BBXDCorrLeadTime.get);
    if (!considerSunDay4LeadTmeCorr) {
      for (i <- 1 to BBXDCorrLeadTime.get) {
        if (isSunday(getShiftedDay(delday, -i)))
          correctedDeliveryDate = getShiftedDay(correctedDeliveryDate, -1)
      }
    }
    correctedDeliveryDate
  }
  
  def getLogTime():Date = Calendar.getInstance().getTime()
  
  def getLogDuration(stDt:java.util.Date):String = {
    var result = " Duration - hh:mm:ss = 0:0:0"  
    val millis = Math.abs(Calendar.getInstance().getTime().getTime() - stDt.getTime());
    result = "  Duration - hh:mm:ss = 0:" +   (TimeUnit.MILLISECONDS.toMinutes(millis)) + ":" + (millis / 1000) % 60 
    result
  }
  
  def getDCDelDate(stDelDate:String):String = {
    var result = ""
    var dcDelDate = getShiftedDay(getDate(stDelDate), RootApp.bbxdLeadTime.toInt)  
    result = isHistoryDate(dcDelDate) match {
      case true  => dateFormat.format(getShiftedDay(new Date(), 0))
      case false => dateFormat.format(dcDelDate)
    }   
    result 
  }
  /**
   * This method format the current date without time 
   * returns format date only.
   */
  def formatCurrDate(selDate: Date): Date = {
    var parseDate: Date = null
    try {
      var newDateFormat = new SimpleDateFormat("dd.MM.yyyy");
      if(selDate != null)
          parseDate = newDateFormat.parse(newDateFormat.format(selDate))
    } catch {
      case e: ParseException => log.error("selDate -> " ,e)
    }
    parseDate
  }
  
   def getLocalDateTime(dtString: String, reqTimeFormat:SimpleDateFormat = null, isSecondsReq: Boolean = false): String = {
    val date = if(isSecondsReq)dateTimewithSecsFormat.parse(dtString) else dateTimeFormat.parse(dtString)
    val tif = if(reqTimeFormat == null)timeFormat else reqTimeFormat
    var result = ""
    if(RootApp.appServerTimeZone == RootApp.timeZone) result = tif.format(date.getTime) else {
      tif.setTimeZone(TimeZone.getTimeZone(RootApp.timeZone))
      result = tif.format(date.getTime)
      log.debug("Actual time "+ dtString +"sent to convert into locat time based on time zone "+ RootApp.timeZone+ " is "+result)
    }
    result
  }
   
   def getLocalDateTimeAutoExport(dtString: String, reqTimeFormat:SimpleDateFormat = null, isSecondsReq: Boolean = false): String = {
    val date = if(isSecondsReq)dateTimewithSecsFormat.parse(dtString) else dateTimeFormatAutoExport.parse(dtString)
    val tif = if(reqTimeFormat == null)timeFormatAutoExport else reqTimeFormat
    var result = ""
    if(RootApp.appServerTimeZone == RootApp.timeZone) result = tif.format(date.getTime) else {
      tif.setTimeZone(TimeZone.getTimeZone(RootApp.timeZone))
      result = tif.format(date.getTime)
      log.debug("Actual time "+ dtString +"sent to convert into locat time based on time zone "+ RootApp.timeZone+ " is "+result)
    }
    result
  }
  
  def currentLocaleTime(timeFormat:SimpleDateFormat = new SimpleDateFormat("HH:mm")):String={
    val dateTimewithSesFormat = new SimpleDateFormat("dd.MM.yyyy HH:mm:ss")
    val date = dateTimewithSesFormat.format(new Date())
    getLocalDateTime(date,timeFormat)
  }
   // current system time HH:mm and specify current to extends for some milli second passing long value in millisconds
  def getTimeinHHmmExtend(extend:Long):String={
   val sdf:SimpleDateFormat = new SimpleDateFormat("HH:mm")
     val date:java.util.Date = new Date()
    val hhmm:String = sdf.format(date.getTime()-extend)
    hhmm
  }
  
  
  def getDatesBetweenDates(startDate: java.util.Date, endDate: java.util.Date): List[Date] = {
    var lisOfDates = new ListBuffer[Date]()
    
   // lisOfDates.append(startDate)
    val calender = Calendar.getInstance()
    calender.setTime(startDate)
    while (calender.getTime().before(endDate)) {
      val resultDate = calender.getTime()
      lisOfDates.append(resultDate)
      calender.add(Calendar.DATE, 1)
    }
    
     lisOfDates.append(endDate)
    lisOfDates.toList
  }
    /* convert string into int without this(: of HH:mm) */
  def StringHHmmToIntHHmm(hhmm: String): Int = {
    val time = Integer.parseInt(hhmm.replace(":", "").substring(0, 4)) // convert string into int without this(: of HH:mm) 
    time
  }


  def isCotTimeReached4xportDSD(ele: String): Boolean = {
    var cotCheck = false
    // StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime-0)).substring(0,5)) >= StringHHmmToIntHHmm(ele.cot) && StringHHmmToIntHHmm(ele.cot) >= StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime-intervalDurationMillis)).substring(0,5))
    if (!(ele == null) && !ele.isEmpty()) {
      cotCheck = StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)).substring(0, 5)) >= StringHHmmToIntHHmm(ele)
    }
    cotCheck

  }

  
 
 
}//end class