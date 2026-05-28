package net.metrosystems.ufm.preorderingDistribution.entity

import java.util.Date
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppConstants
import java.sql.SQLException
import net.metrosystems.base.util.UFMLogger.log

case class PreOrderDefinitionEntity(periodId: Long,
                                         salesPeriodFrom: Date,
                                         salesPeriodTo: Date,
                                         capturePeriodFrom: Date,
                                         capturePeriodTo: Date,
                                         cot: String,
                                         currentWeek: Int,
                                         description: String) {

  private var _status = ""
  private var _isDefArticlesOrderable = false

  def getStatus = _status
  def setStatus_=(value: String): Unit = {
    _status = value
  }

  def getDefArticlesOrerable = _isDefArticlesOrderable
  def setDefArticlesOrerable_=(value: Boolean): Unit = {
    _isDefArticlesOrderable = value
  }
  
  
   /* convert string into int without this(: of HH:mm) */
  def StringHHmmToIntHHmm(hhmm: String): Int = {
    val time = Integer.parseInt(hhmm.replace(":", "").substring(0, 4)) // convert string into int without this(: of HH:mm) 
    time
  }
  
   def setStatusAndEligibility(): Unit = {
     try {
      val currentDate = DateUtil.getCurrentDate()
      
       ((currentDate.after(capturePeriodTo) && currentDate.before(salesPeriodTo)) || (DateUtil.isSameDay(currentDate, salesPeriodTo) ||  DateUtil.isSameDay(currentDate, capturePeriodTo)))
       match {
        case true => {
          DateUtil.isSameDay(currentDate, capturePeriodTo) match {
            case true  => if (StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)).substring(0, 5)) > StringHHmmToIntHHmm(cot + ":00")) {
             
              /* when cot of capture  period crossed then we have to check captureto and sales from are same day ...only on same day we will make it sales open ..
               *  if salesfrom is not current day then we will put capture close
               */
              if(DateUtil.isSameDay(salesPeriodFrom, capturePeriodTo)){ 
                setDefArticlesOrerable_=(true);
                setStatus_=(RootAppConstants.PREORDERSALESOPEN )
                } else { setDefArticlesOrerable_=(true);setStatus_=(RootAppConstants.PREORDERCAPTURECLOSE )}
              
              } else { setDefArticlesOrerable_=(false);setStatus_=(RootAppConstants.PREORDERCAPTUREOPEN) }
            case false =>  if( DateUtil.isSameDay(currentDate, salesPeriodFrom) || currentDate.after(salesPeriodFrom))
            {
              setStatus_=(RootAppConstants.PREORDERSALESOPEN);setDefArticlesOrerable_=(true)   //sap- open 
            }
            else  {setStatus_=(RootAppConstants.PREORDERCAPTURECLOSE);setDefArticlesOrerable_=(true) }
          }
        }
        case false => {
          (currentDate.before(capturePeriodTo)) match {
            case true => if(DateUtil.isSameDay(currentDate, capturePeriodFrom)){
              setStatus_=(RootAppConstants.PREORDERCAPTUREOPEN);setDefArticlesOrerable_=(false)
            }else{
              setStatus_=(RootAppConstants.PUBLISH);setDefArticlesOrerable_=(false)
            }
            case false =>  if(currentDate.after(salesPeriodTo))setStatus_=(RootAppConstants.PREORDERSALESCLOSE);setDefArticlesOrerable_=(false) // sap closed
          }
          
        }
      }
    }  
    catch {
      case se: SQLException =>
        log.error("getPreOrdStoreEntities() is failed :", se)
      case e: Exception =>
        log.error(" getPreOrdStoreEntities() is failed :", e)
    }
  } // end of getPreOrdStoreEntities
  
}