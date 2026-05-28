package net.metrosystems.ufm.stockorder.comp

import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.stockorder.StockOrderScreen
import net.metrosystems.ufm.stockorder.entity.StkOrdGlue
import org.apache.wicket.model.IModel
import net.metrosystems.ufm.stockorder.entity.StkOrdDelDayEntity
import net.metrosystems.ufm.stockorder.entity.StkOrdHistoricalSalesEntity
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.data.ListDataProvider
import scala.collection.JavaConversions._
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.label.MSLabel
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import java.util.Calendar
import java.util.GregorianCalendar
import java.text.SimpleDateFormat
import java.util.Date
import net.metrosystems.ufm.palfactor.service.PalFactorService
import net.metrosystems.base.util.UFMLogger.log
import org.apache.wicket.spring.injection.annot.SpringBean
import java.math.BigDecimal
import java.text.DecimalFormat
import org.apache.wicket.AttributeModifier
import org.apache.wicket.model.{IModel, Model}
import java.time.ZoneId
import java.time.LocalDate
import java.util.Locale
import java.time.temporal.WeekFields
import java.util.GregorianCalendar
import net.metrosystems.base.web.component.wmc.RowWMC

class StockOrderWeekSalesInfo(id: String,im: IModel[StkOrdDelDayEntity],mainPage:StockOrderScreen,artNo:Int,varNo:Int,gebiNo:Int,dcNo:Int) extends Panel(id) {
  
  var currentWeekSalesInfo =ListBuffer(("2022-20", "1000.00"),("2022-21", "1000.00"),("2022-22", "1000.00"),("2022-23", "1000.00"),("2022-23", "1000.00"))
 // currentWeekSalesInfo.++(])
  var histroyWeekSalesInfo =ListBuffer(("2021-20", "1000.00"),("2021-21", "1000.00"),("2021-22", "1000.00"),("2021-23", "1000.00"),("2021-23", "1000.00"))

  val salesInfowmc1 = new WebMarkupContainer("salesInfowmc")
  salesInfowmc1.setOutputMarkupId(true)
  add(salesInfowmc1)  
  
  @SpringBean
  var palFactorService:PalFactorService=_
  //TODO - configure the "glue" with proper DI and turn into service - this is pure crap (blame management :) )
  var stkOrdGlue:StkOrdGlue = new StkOrdGlue(palFactorService)
  val simpleDateFormat = new SimpleDateFormat("yyyyMMdd")
  var date =new Date()
//   simpleDateFormat.setLenient(false)
   //val deldatee = simpleDateFormat.parse("20221231")
   
  var deldate = new Date()
  im.getObject().ordEntities.foreach{ele=>(
       deldate = ele.delDay
     // var deldate = ele.delDay
      )}
  var df = new DecimalFormat("0.00")
  val calender = new GregorianCalendar()
  calender.setFirstDayOfWeek(Calendar.MONDAY)
  calender.setMinimalDaysInFirstWeek(4)
  calender.setTime(deldate)
  var delWeek = calender.get(Calendar.WEEK_OF_YEAR)
  calender.setTime(date)
  var cWeek = calender.get(Calendar.WEEK_OF_YEAR)-1
  var cw = cWeek

  var pWeek = delWeek+2
  var pw = pWeek
  var cYear = calender.get(Calendar.YEAR)
   val currentWeekContainer1 = new WebMarkupContainer("currentWeekContainer")
      salesInfowmc1.add(currentWeekContainer1)
      currentWeekContainer1.setOutputMarkupId(true)
      currentWeekContainer1.setVisible(true)
      currentWeekContainer1.setOutputMarkupPlaceholderTag(true)
      val salesData = mainPage.values//stkOrdGlue.historicalSalesData(deldate,cYear,cWeek,delWeek)
      var i = 0
      currentWeekSalesInfo.clear()
      histroyWeekSalesInfo.clear()
      var cWeekCount  = 0
      var pWeekCount = 0
      var cyr = ""
      var csales = ""
      var pyr = ""
      var psales = ""
     while(i<6){
       cyr = ""
       csales = ""
       pyr = ""
       psales = ""
      salesData.foreach(ele=>{  
        if(ele.week==cWeek && cYear == ele.year && artNo == ele.artNr && varNo == ele.varNr && gebiNo == ele.gebiNr && ele.dcNr == dcNo)
        {
          cyr  = cYear.toString().concat("-").concat(cWeek.toString())
          csales = ele.Sales.toString()
          currentWeekSalesInfo.append((cyr,csales))
          cWeekCount = cWeekCount+1
        }
        })
        salesData.foreach(ele=>{       
        if(ele.week==pWeek && cYear-1 == ele.year && artNo == ele.artNr && varNo == ele.varNr && gebiNo == ele.gebiNr &&  ele.dcNr == dcNo)
        {
          pyr  = (cYear-1).toString().concat("-").concat(pWeek.toString())
          psales = ele.Sales.toString()
          histroyWeekSalesInfo.append((pyr,psales))
          pWeekCount = pWeekCount+1
        
        }
        })
        if(cyr == "")
        {
         currentWeekSalesInfo.append(((cYear).toString().concat("-").concat(cWeek.toString()),"0"))
        }
        if((psales == ""))
        {
          histroyWeekSalesInfo.append(((cYear-1).toString().concat("-").concat(pWeek.toString()),"0"))
        }
//       if((csales == "") && (salesData.contains(artNo,varNo,gebiNo,dcNo)))
//        {
//          histroyWeekSalesInfo.append(((cYear).toString().concat("-").concat(cWeek.toString()),df.format(0.00)))
//        }
        i =i+1      
        cWeek = cWeek-1
        pWeek = pWeek-1
        
        
      }
      if(cWeekCount == 0 && pWeekCount == 0){
      currentWeekSalesInfo.clear()
      histroyWeekSalesInfo.clear()
      }
      var salesIdldv = new ListDataProvider[(String,String)](currentWeekSalesInfo.toList)

      /* now the data rows */
      var salesInfoList = createStoreIDDataView(salesIdldv, currentWeekContainer1)
      // add the dataView to the HTML container
      currentWeekContainer1.add(salesInfoList)
      
      
      
      def createStoreIDDataView(ldp: ListDataProvider[(String,String)], tblWmc: WebMarkupContainer): DataView[(String,String)] = {
    var dcStoreDataView = new DataView[(String,String)]("currentWeekList", ldp) {

      @Override
      def populateItem(item1: Item[(String,String)]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme */
        val rowWmc = new WebMarkupContainer("currentWeekwmc")
        item1 add rowWmc
        //item1.getIndex
        val CurrentSalesInfo = item1.getModelObject()
        val CurrentSalesInfo1 = CurrentSalesInfo
        if(CurrentSalesInfo1._1.length()>0){
        if (CurrentSalesInfo1._1.contains("-".concat((cw).toString())) == false)
        {
          cYear.toString().concat("-").concat(cWeek.toString())
        }}
        val isEditable = false
        var oqMSCSettings = MSCompSettings(() => true, () => isEditable)
       val weeknum= new MSLabel("weeknum", VarModel(CurrentSalesInfo._1)).setVisible(true)
       val salesInfo= new MSLabel("salesInfo", VarModel(CurrentSalesInfo._2)).setVisible(true)
        //ordQtyTxtBx.add(new PatternValidator("^(?=.+)(?:[1-9]\\d*|0)?(?:\\.\\d+)?$"))
        if(item1.getIndex % 2 == 0)
        {
          
         weeknum.add(getBlockAttModifier())
          salesInfo.add(getBlockAttttModifier())
          rowWmc.add(salesInfo)
         rowWmc.add(weeknum)
         rowWmc.add(getBlockAtttModifierHeader())
        }else{
        
       //rowWmc.add(getBlockAtttModifierHeader())
           weeknum.add(getBlockAttModifier)
        salesInfo.add(getBlockAtttModifier())
        rowWmc.add(salesInfo)
        rowWmc.add(weeknum)
        }

      }

      /* val suppliers= new MSLabel("suppliers", VarModel("Suppliers"))
       tblWmc.add(suppliers)
        tblWmc.add(MSAjaxLink("callSupplLnk",
    (target: AjaxRequestTarget) => {
      //showSGArtInfoModal(target, sgModal, sgArtList)
    })(MSCompSettings(() => true, () => true)))*/

    }

    dcStoreDataView
  }
  
  
  
   val historyWeekContainer1 = new WebMarkupContainer("historyWeekContainer")
      salesInfowmc1.add(historyWeekContainer1)
      historyWeekContainer1.setOutputMarkupId(true)
      historyWeekContainer1.setVisible(true)
      historyWeekContainer1.setOutputMarkupPlaceholderTag(true)
     

      /* To create the article list data view */
      var historySalesIdldv = new ListDataProvider[(String,String)](histroyWeekSalesInfo)

      /* now the data rows */
      var historySalesInfoList = createHistroySalesDataView(historySalesIdldv, historyWeekContainer1)
      // add the dataView to the HTML container
      historyWeekContainer1.add(historySalesInfoList)
      
      
      
    def createHistroySalesDataView(ldp: ListDataProvider[(String,String)], tblWmc: WebMarkupContainer): DataView[(String,String)] = {
    var dcStoreDataView = new DataView[(String,String)]("historyWeekList", ldp) {

      @Override
      def populateItem(item1: Item[(String,String)]) {
        /*This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme*/
        val rowWmc = new WebMarkupContainer("historyWeekwmc")
        item1 add rowWmc
        val CurrentSalesInfo = item1.getModelObject()
        val isEditable = false
        var oqMSCSettings = MSCompSettings(() => true, () => isEditable)
        val weeknum= new MSLabel("historyweeknum", VarModel(CurrentSalesInfo._1)).setVisible(true)
        val salesInfo= new MSLabel("historysalesInfo", VarModel(CurrentSalesInfo._2)).setVisible(true)
        if(item1.getIndex%2==0)
        {
          weeknum.add(getBlockAttModifier())
          salesInfo.add(getBlockAttttModifier())
           if(CurrentSalesInfo._1.contains("-".concat((delWeek).toString()))){
           weeknum.add(getRedAttModifier)
           salesInfo.add(getRedAtttModifier())
           }
          rowWmc.add(salesInfo)
         rowWmc.add(weeknum)
         rowWmc.add(getBlockAtttModifierHeader())
        }else{
         
       //rowWmc.add(getBlockAtttModifierHeader())
           weeknum.add(getBlockAttModifier)
        salesInfo.add(getBlockAtttModifier())
        if(CurrentSalesInfo._1.contains("-".concat((delWeek).toString()))){
           weeknum.add(getRedAttModifier)
           salesInfo.add(getRedAtttModifier())
           }
        rowWmc.add(salesInfo)
        rowWmc.add(weeknum)
        }

      }

      /* val suppliers= new MSLabel("suppliers", VarModel("Suppliers"))
       tblWmc.add(suppliers)
        tblWmc.add(MSAjaxLink("callSupplLnk",
    (target: AjaxRequestTarget) => {
      //showSGArtInfoModal(target, sgModal, sgArtList)
    })(MSCompSettings(() => true, () => true)))*/

    }

    dcStoreDataView
  }
   def getRedAttModifier(): AttributeModifier = {
    var style = "color:red;"
    return new AttributeModifier("style", new Model[String](style))
  } // end of getRedAttModifier
   def getRedAtttModifier(): AttributeModifier = {
    var style = "color:red;float:right;"
    return new AttributeModifier("style", new Model[String](style))
  } // end of getRedAttModifier
def getBlockAttModifier(): AttributeModifier = {
    var style = "color:black;"
    return new AttributeModifier("style", new Model[String](style))
  }
def getBlockAtttModifier(): AttributeModifier = {
    var style = "color:black;float:right;"
    return new AttributeModifier("style", new Model[String](style))
  }
def getBlockAtttModifierHeader(): AttributeModifier = {
    var style = "color:black;background:#C0C0C0"
    return new AttributeModifier("style", new Model[String](style))
  }
def getBlockAttttModifier(): AttributeModifier = {
    var style = "color:black;float:right;"
    return new AttributeModifier("style", new Model[String](style))
  }
  
}