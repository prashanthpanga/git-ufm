package net.metrosystems.ufm.common.webservice.vto

import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import java.text.SimpleDateFormat
import net.metrosystems.base.web.RootAppConstants

object CheckValidDate {
  val realholidays = RootApp.holidayList
  lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()
  val simpleDateFormat = new SimpleDateFormat("dd-MM-yyyy")
  
  def strToDate(str: String): Option[Date] = {
    try {
      Some(simpleDateFormat.parse(str))
    } catch {
      case e: Exception => None
    }
  }

  def isSaturdayDeliveryDay(date: Date): Boolean =
    (if (DateUtil.isSaturday(date))
      !actualParamConfig.satIsDeliveryDay
    else false)

  def isSundayDeliveryDay(date: Date): Boolean =
    (if (DateUtil.isSunday(date))
      !actualParamConfig.sunIsDeliveryDay
    else false)

  def isGivenDateHoliday(date: Date): Boolean =
    (if (realholidays.contains(date)) {
      if (actualParamConfig.noDeliveryOnHoliday) true
      else false
    } else false)

  def checkIsValid(givenDate: Date): Date = {
    var modifiedDate: Date = null
    try {
      val isHoliday = isSaturdayDeliveryDay(givenDate) || isSundayDeliveryDay(givenDate) || isGivenDateHoliday(givenDate)
      modifiedDate = if (isHoliday) DateUtil.getNextDayDate(givenDate) else givenDate
      if (isSundayDeliveryDay(modifiedDate)) modifiedDate = DateUtil.getNextDayDate(modifiedDate)
      if (isGivenDateHoliday(modifiedDate)) modifiedDate = DateUtil.getNextDayDate(modifiedDate)
      modifiedDate
    } catch {
      case e: Exception => log.error("failed to check deldates", e)
      throw new CustomExceptions(RootAppConstants.WS_GIVEN_DATE_VALIDATION_FAILED)
    }
    modifiedDate
  }

  def getStocDistDelDate(delDate: Date): Date = checkIsValid(DateUtil.getNextDayDate(delDate))
  
  def checkIsGivenDateValid(date: Date, isCloseOnSat: Boolean, isCloseOnSun: Boolean, isCloseOnHoli: Boolean): String = {
    var response = ""
    try {
      if (DateUtil.isSaturday(date) && isCloseOnSat) response = RootAppConstants.WS_GIVEN_DATE_IS_SAT
      else if (DateUtil.isSunday(date) && isCloseOnSun) response = RootAppConstants.WS_GIVEN_DATE_IS_SUN
      else if (realholidays.contains(date) && isCloseOnHoli) response = RootAppConstants.WS_GIVEN_DATE_IS_HOLIDAY
      else response
    } catch {
      case e: Exception =>
        log.error("checkIsGivenDateValid() failed to check given date", e)
        throw new CustomExceptions(RootAppConstants.WS_GIVEN_DATE_VALIDATION_FAILED)
    }
    response
  }

}