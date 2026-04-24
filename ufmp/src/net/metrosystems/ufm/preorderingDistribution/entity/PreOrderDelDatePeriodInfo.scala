package net.metrosystems.ufm.preorderingDistribution.entity

import java.util.Date
import net.metrosystems.base.util.DateUtil
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap
import org.apache.wicket.markup.html.WebMarkupContainer

@serializable
case class PreOrderDelDatePeriodInfo( preordArtID:Int, preOrderDelDayId:Int,
    salesDay: Date,
                                     delDayStore: Date,
                                     delDayDc: Date,isExported:Boolean) {

  var totalStockforDelday = 0.0f
  var storesInfoList: ListBuffer[PreOrderStoreInfo] = ListBuffer[PreOrderStoreInfo]()
  var suppsList = HashMap[Int, ListBuffer[PreOrderSupplierInfo]]()
  var exportCheckdelDateLevel = false
  var artleveldeldays:WebMarkupContainer =null
  var isorderable:Boolean=false
  def setExportCheckdelDateLevel_=(value:Boolean): Unit =
  {
    exportCheckdelDateLevel=value
  }
  
  def getExportCheckdelDateLevel = exportCheckdelDateLevel
  var stateChange:Boolean= false
  var totalQty=0.0f
  var totalDcQty=0.0f
  
  def gettotalQty:Float = {
    totalQty=0
    storesInfoList.foreach(ele=>{
    totalQty=totalQty+ele._storeQty
    
  })
  totalQty
  }
  
  
  def gettotalDcQty(Dc:Int):Float = {
    totalDcQty=0
    storesInfoList.filter { ele => ele.dc==Dc }.foreach(ele=>{
    totalDcQty=totalDcQty+ele._storeQty
    
  })
  totalDcQty
  }

  def getstores = {storesInfoList.sortBy(_.hier_lfd).map(_.storeID.toString())}
  def getsuppList:ListBuffer[PreOrderSupplierInfo]={
    var supps= ListBuffer[PreOrderSupplierInfo]()
    if(suppsList.size>0)
       supps= suppsList.values.toList.head
       supps
  }
  var suppliers = getsuppList.map(_.suppNO.toString())

  var listOfDates = {
    var listOfDates = List[Date]()
    listOfDates = listOfDates.+:(delDayDc)
    listOfDates = listOfDates.+:(delDayStore)
    listOfDates = listOfDates.+:(salesDay)
    listOfDates
  }
}

