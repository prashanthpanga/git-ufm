package net.metrosystems.ufm.preorderingDistribution.entity

import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.sql.Connection
import org.apache.wicket.markup.html.WebMarkupContainer

@serializable
case class PreOrderArticleInfo(
    var preordID:Int,
    
  var artNo: Int,
  var varNo: Int,
  var gebi: Int,
  var moq: Float =0.0f,
  var comment: String="",
  var returns: Int=0,
  var projID: Int,
  var proArtId:Int,
  var eksg: Int,
  var projType: Int, var preferrredSupplier:Int
  ) {
  var pt: String=""
  var subSysNr:Int=0
  var sortText:String=""
  var sizeText:String =""
  var artDesc: String=""
  var sgNr:Int=0
  var varDesc: String=""
  var stateChange:Boolean =false
  var flowType =""
  var buc:Float= 0.0f
  var preOrderGlue = new PreOrderDistributionGlue()
  var deldateList: ListBuffer[PreOrderDelDatePeriodInfo] = ListBuffer[PreOrderDelDatePeriodInfo] ()
  var modifiedType=""
  var splPrice=0.0f
  var buyingPrice=0.0f
  var storeList:String=""
  var expQty:Int=0
  var targetQty=0
  var exportCheck:Boolean=false
  var totalDCSuppList = HashMap[Int, ListBuffer[PreOrderSupplierInfo]]()
  var suppliers =ListBuffer[String]()
  var dcMoqMap =HashMap[Int, (Float,Boolean)]()
  var wishedQty =0
  var artlevelExpAll:WebMarkupContainer =null
  var stores= ListBuffer[Int]()
  def getFlowtype:String={
    
    var flowType=""
    if(projType ==2) flowType="STAS"
	else if(projType ==4) flowType="DSD"
    else if (projType==3) flowType="BBXDDSD"
    else if(projType ==0  || projType ==1) flowType="BBXD"
    flowType
  }
  
  
  def getWishedQty ={
    wishedQty=0
    deldateList.foreach(ele=>{
      wishedQty= wishedQty+ele.gettotalQty.toInt
    } )
    wishedQty
  }
  
  
  def avg = new ArtVarGeb(artNo, varNo, gebi)
  def getdcList = {
    var dcList=ListBuffer[Int]()
    if(deldateList.size>0){
      dcList = deldateList.head.storesInfoList.map(_.dc)
    }
    dcList.distinct
    }

  def setDCSuppInfo(con: Connection) = {
    var delDayIds = new StringBuffer()
    val lst = deldateList.map(_.preOrderDelDayId)
    lst.foreach(deldayId => {
      delDayIds.append(deldayId)
      delDayIds.append(",")
    })

    delDayIds = delDayIds.deleteCharAt(delDayIds.length() - 1)
    val savedSuppsList = preOrderGlue.loadSavedSuppliersInfo(delDayIds.toString(), con)
    val savedSuppsMap = savedSuppsList.groupBy(suppInfo => (suppInfo.delDayId, suppInfo.suppNO, suppInfo.dcNum))

    deldateList.foreach(ele => {
      ele.storesInfoList.map(_.dc).distinct.foreach(dcnum => {

        suppliers.foreach(supp => {

          if (savedSuppsMap.contains((ele.preOrderDelDayId, supp.toInt, dcnum))) {
            val suppEnty = savedSuppsMap.get((ele.preOrderDelDayId, supp.toInt, dcnum)).get.head
            val suppMoq = preOrderGlue.getSuppMOQAndFactor(avg, supp.toInt, con)
            suppEnty.suppMoq = suppMoq._1
            suppEnty.suppOrderFactor = suppMoq._2
            if (ele.suppsList.contains(dcnum)) ele.suppsList.get(dcnum).get.+=(suppEnty) else ele.suppsList.+=(dcnum -> ListBuffer(suppEnty))

          } else {
            val suppEnty = new PreOrderSupplierInfo(ele.preOrderDelDayId, 111, supp.toInt, dcnum, 0,0.00f)
            val suppMoq = preOrderGlue.getSuppMOQAndFactor(avg, supp.toInt, con)
            suppEnty.suppMoq = suppMoq._1
            suppEnty.suppOrderFactor = suppMoq._2
            if (ele.suppsList.contains(dcnum)) ele.suppsList.get(dcnum).get.+=(suppEnty) else ele.suppsList.+=(dcnum -> ListBuffer(suppEnty))

          }

        })
        if (!dcMoqMap.contains(dcnum)) dcMoqMap.+=(dcnum -> preOrderGlue.getSuppMOQAndFactor(avg, dcnum, con))

      })
    })
    
    moq = dcMoqMap.values.head._1
  }

    
}