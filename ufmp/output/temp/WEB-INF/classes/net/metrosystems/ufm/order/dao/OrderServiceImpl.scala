package net.metrosystems.ufm.order.dao

import scala.collection.mutable.ListBuffer
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.stereotype.Service
import org.springframework.transaction.annotation.Transactional
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import net.metrosystems.ufm.stockassignment.entity.StockAssignDCEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignStockDetailsEntity
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import java.util.Date
import java.util.Calendar
import net.metrosystems.ufm.generalparameter.entity.SteeringParamTabGlue
import net.metrosystems.base.util.HolidayUtil
import scala.collection.mutable.Set
import net.metrosystems.base.util.DateUtil

trait OrderService {
  

  /**
   * Get the stock orders based on a search criteria
   * @param searchCriteria - list of parameters to pass.
   */
  def getStockOrderDetails(dcEntity:StockAssignDCEntity,searchCriteria: List[Any], puar: Int): List[StockAssignStockDetailsEntity]
  
  /**
   * Get the data for selfservice stock order screen
   * @param selfServiceStockOrderStockCriteria
   */
  def loadSelfServiceOrders(selfServiceStockCriteria: SelfServiceStockOrderFilter,userId:String): List[SelfServiceStockOrderArticleEntity]
  /**
   * Save then export the self service stock orders
   * @
   */
  def exportSelfServiceOrders(selfServiceStockFilter: SelfServiceStockOrderFilter,selfServiceStockOrdersList:ListBuffer[SelfServiceStockOrderArticleEntity],userID: String): Int
  def loadReportData(selfServiceStockCriteria: SelfServiceStockOrderFilter,userId:String): List[SelfServiceStockOrderArticleEntity]
 
  /**
   * Calculate the lead time for delivery
   */
  def calculateLeadTime(selfServiceStockCriteria: SelfServiceStockOrderFilter): Date
}
@Service
class OrderServiceImpl extends OrderService {
  @Autowired
  var orderDAO:OrderDAO = _
  
 /**
   * Get the stock orders based on a search criteria
   * @param searchCriteria - list of parameters to pass.
   */
  @Transactional(readOnly=true)
  def getStockOrderDetails(dcEntity:StockAssignDCEntity,searchCriteria: List[Any], puar: Int): List[StockAssignStockDetailsEntity] = {
    orderDAO.getStockOrderDetails(searchCriteria, puar);
  }
  
  private def isOrderExistsInOrdStMap(ordNo: Int,dcEntity:StockAssignDCEntity): Boolean = {
    dcEntity.ordStMap.get(ordNo).getOrElse(new ListBuffer).size > 0
  }
  @Transactional
  def loadSelfServiceOrders(selfServiceStockFilter: SelfServiceStockOrderFilter,userId:String): List[SelfServiceStockOrderArticleEntity] ={
    //RootApp.proxyMD.getArticleInfoMap(validityDate, artVG, con)
    orderDAO.loadSelfServiceOrders(selfServiceStockFilter,userId)
  }
  @Transactional
  def loadReportData(selfServiceStockFilter: SelfServiceStockOrderFilter,userId:String): List[SelfServiceStockOrderArticleEntity] ={
    //RootApp.proxyMD.getArticleInfoMap(validityDate, artVG, con)
    orderDAO.loadReportData(selfServiceStockFilter,userId)
  }
  @Transactional
  def exportSelfServiceOrders(selfServiceStockFilter: SelfServiceStockOrderFilter,selfServiceStockOrdersList:ListBuffer[SelfServiceStockOrderArticleEntity],userID: String): Int = {
    orderDAO.exportSelfServiceOrders(selfServiceStockFilter,selfServiceStockOrdersList,userID)
  }

  def calculateLeadTime(selfServiceStockCriteria: SelfServiceStockOrderFilter): Date = {
    val leadTime = orderDAO.calculateLeadTimeForSSSO(selfServiceStockCriteria)
    val steeringParam = (new SteeringParamTabGlue).loadSteeringParam
    val saturdayIsDeliveryDay = steeringParam.satIsDeliveryDay
    val sundayIsDeliveryDay = steeringParam.sunIsDeliveryDay
    
    val today = Calendar.getInstance()
    DateUtil.removeTime(today)
    val lastDay = Calendar.getInstance()
    lastDay.add(Calendar.DATE, 14) //calculate the holidays for the following 2 weeks
    
    val holidays = getHolidays(steeringParam.noDeliveryOnHoliday99, selfServiceStockCriteria.storeHierLfd.get, today.getTime(), lastDay.getTime())
    
    def calculateLeadTime(daysLeft: Int): Unit = {
      if(daysLeft != 0) {
        var jumpToday = false
        today.add(Calendar.DATE, 1)
        
        if(holidays.contains(today.getTime())) {
          jumpToday = true
        }
        
        if(!jumpToday && today.get(Calendar.DAY_OF_WEEK) == Calendar.SATURDAY && !saturdayIsDeliveryDay) {
          jumpToday = true
        }
        
        if(!jumpToday && today.get(Calendar.DAY_OF_WEEK) == Calendar.SUNDAY && !sundayIsDeliveryDay) {
          jumpToday = true
        }
        
        if(jumpToday) {
          calculateLeadTime(daysLeft)
        } else {
          calculateLeadTime(daysLeft - 1)
        }
      }
    }
    
    calculateLeadTime(leadTime)
    
    today.getTime()
  }
  
  private def getHolidays(noDeliveryOnHoliday99: Boolean, storeHierLfd: Int, from: Date, to: Date): Set[Date] = {
    val holidayUtil = new HolidayUtil()
    
    val holidays = holidayUtil.loadStoreHoliday(from, to, storeHierLfd).to[Set]
    if(noDeliveryOnHoliday99) {
      holidays.++=(holidayUtil.loadHolidays99(from, to, Some(storeHierLfd)))
    }
    
    holidays
  }
}