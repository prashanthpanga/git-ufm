package net.metrosystems.ufm.preorderingDistribution.entity

import java.util.Date
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppConstants
import java.sql.SQLException
import net.metrosystems.base.util.UFMLogger.log

case class PreOrderStoreCapturingEntity(salesPeriodFrom: Date,
                                   salesPeriodTo: Date,
                                   captureFrom: Date,
                                   captureTo: Date,
                                   salesDescription: String,
                                   cot:String,
                                    defId:Long) {
  
  var _status = ""
  def getStatus = _status
  def setStatus_=(value: String): Unit = {
    _status = value
  }
  
   /* convert string into int without this(: of HH:mm) */
  def StringHHmmToIntHHmm(hhmm: String): Int = {
    val time = Integer.parseInt(hhmm.replace(":", "").substring(0, 4)) // convert string into int without this(: of HH:mm) 
    time
  }
  
   def setStatusAndEligibility(): Unit = {
    try {
      val currentDate = new Date()
       ((currentDate.after(captureTo) && currentDate.before(salesPeriodTo)) || (DateUtil.isSameDay(currentDate, salesPeriodTo) ||  DateUtil.isSameDay(currentDate, captureTo)))
       match {
        case true => {
          DateUtil.isSameDay(currentDate, captureTo) match {
            case true  => if (StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)).substring(0, 5)) > StringHHmmToIntHHmm(cot + ":00")) {
              if(DateUtil.isSameDay(salesPeriodFrom, captureTo))setStatus_=(RootAppConstants.PREORDERSALESOPEN ) else setStatus_=(RootAppConstants.PREORDERCAPTURECLOSE )
              } 
            else { setStatus_=(RootAppConstants.PREORDERCAPTUREOPEN) }
            case false =>  if( DateUtil.isSameDay(currentDate, salesPeriodFrom) || currentDate.after(salesPeriodFrom))
            {
              setStatus_=(RootAppConstants.PREORDERSALESOPEN) //sap- open 
            }
            else
              
              setStatus_=(RootAppConstants.PREORDERCAPTURECLOSE) // cap -clo
          }
        }
        case false => {
          (currentDate.before(captureTo)) match {
            case true => setStatus_=(RootAppConstants.PUBLISH) 
            case false =>  if(currentDate.after(salesPeriodTo))setStatus_=(RootAppConstants.PREORDERSALESCLOSE) // sap closed
          }
          
        }
      }
    } catch {
      case se: SQLException =>
        log.error("getPreOrdStoreEntities() is failed :", se)
      case e: Exception =>
        log.error(" getPreOrdStoreEntities() is failed :", e)
    }
  }

}


