package net.metrosystems.ufm.preorderingDistribution.entity

import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions.seqAsJavaList
import scala.collection.mutable.ListBuffer
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.list.ListItem
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.RepeatingView
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.textfield.FloatModel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.ordermaintenance.entity.OMUtilGlue
import net.metrosystems.ufm.preorderingDistribution.PreOrderingDistScreen
import org.apache.wicket.markup.html.list.ListView

class PreOrderArtSuppDCEntity(id: String, delDayList: ListBuffer[PreOrderDelDatePeriodInfo], artEnty: PreOrderArticleInfo, dc: String, mainPage: PreOrderingDistScreen) extends Panel(id) {

  var listOfAllSuppliers = List[String]()
  listOfAllSuppliers.++=(artEnty.suppliers)
  var tabIndex = 1
  val artwmc = new WebMarkupContainer("suppwmccontainer")
  artwmc.setOutputMarkupId(true)
  add(artwmc)

  artwmc.add(new MSLabel("empty", VarModel("")))

  val totalQtyForDcdeldayRV = new ListView("totalQtyForDcdeldayRV", delDayList) {
    def populateItem(item1: ListItem[PreOrderDelDatePeriodInfo]) {
      val delDayEnty = item1.getModelObject()
      val delDayDCTotalQtywmc = MSWebMarkupContainer("delDayDCTotalQty")
      delDayDCTotalQtywmc.setOutputMarkupId(true)
      delDayDCTotalQtywmc.setOutputMarkupPlaceholderTag(true)

      //textbox creation
      val totalDcQty = textBox("totalDcQty", VarModel(delDayEnty.gettotalDcQty(dc.toInt)), delDayDCTotalQtywmc, null, null)
      totalDcQty.setOutputMarkupId(true)
      delDayEnty.storesInfoList.filter(_.dc==(dc.toInt)).foreach(ele=> ele.suppDcTotalQtyMarkUpContainer=totalDcQty)

      item1.add(totalDcQty)
      item1 add delDayDCTotalQtywmc

    }
  }
  artwmc.add(totalQtyForDcdeldayRV)

  val suppidcontainer = new WebMarkupContainer("suppidcontainer")
  artwmc.add(suppidcontainer)
  suppidcontainer.setOutputMarkupId(true)
  suppidcontainer.setVisible(true)
  suppidcontainer.setOutputMarkupPlaceholderTag(true)
  listOfAllSuppliers = listOfAllSuppliers.sortWith(_.toInt < _.toInt)

  /* To create the article list data view */
  var suppIdldv = new ListDataProvider[String](listOfAllSuppliers)

  /* now the data rows */
  var suppIdList = createSuppIDDataView(suppIdldv, suppidcontainer)
  // add the dataView to the HTML container
  suppidcontainer.add(suppIdList)

  /* start generating the DC tables */
  val suppTableList = new RepeatingView("suppTableList")
  //saArtListForm add dcTableList
  artwmc add suppTableList
  

  artEnty.deldateList.sortBy(_.salesDay).foreach { ele =>
    val suppsList = ele.suppsList.get(dc.toInt).toList.head.toList.sortBy(_.suppNO)
    generateSuppTable(suppsList, ele, suppTableList)
  }

  def generateSuppTable(dataList: List[PreOrderSupplierInfo], delDayEnty: PreOrderDelDatePeriodInfo, suppTableList: RepeatingView) = {

    val suppList = new WebMarkupContainer(suppTableList.newChildId())
    suppList.setOutputMarkupId(true)
    //to generate alternate even odd rows whether it is article row or supplier row
    //  supList.add(new AttributeModifier("class", getCssClass()))
    suppTableList.add(suppList)

    val suppwmc = new WebMarkupContainer("suppwmc")
  
    delDayEnty.storesInfoList.filter(_.dc==(dc.toInt)).foreach(ele=> ele.suppDcMarkUpContainer=suppwmc)
   
  
    suppList.add(suppwmc)
    suppwmc.setOutputMarkupId(true)
    suppwmc.setVisible(true)
    suppwmc.setOutputMarkupPlaceholderTag(true)

    val _masterList: ListBuffer[PreOrderSupplierInfo] = new ListBuffer()
    _masterList.++=:(dataList.sortBy(_.suppNO))
    val totalDCQty = delDayEnty.gettotalDcQty(dc.toInt)
    
    
   if((_masterList.filter { ele => ele.qty>0 }).size==0){
    if (artEnty.preferrredSupplier!=0 && !dataList.groupBy(_.suppNO).get(artEnty.preferrredSupplier).get.isEmpty) 
      {
      _masterList.groupBy(_.suppNO).get(artEnty.preferrredSupplier).get.head.qty = totalDCQty
      
      
      }    
    else _masterList.head.qty = totalDCQty
   }

    /* now the data rows */
    var suppliersList = createDataViewforSupplier(new ListDataProvider[PreOrderSupplierInfo](_masterList), delDayEnty, suppwmc, suppTableList)
    // add the dataView to the HTML container
    suppwmc.add(suppliersList)

    suppliersList.setOutputMarkupId(true)
    suppliersList.setOutputMarkupPlaceholderTag(true)

  }

  val suppdcidcontainer = new WebMarkupContainer("suppdcidcontainer")
  artwmc.add(suppdcidcontainer)
  suppdcidcontainer.setOutputMarkupId(true)
  suppdcidcontainer.setVisible(true)
  suppdcidcontainer.setOutputMarkupPlaceholderTag(true)
  listOfAllSuppliers = listOfAllSuppliers.sortWith(_.toInt < _.toInt)

  /* To create the article list data view */
  var suppDcIdldv = new ListDataProvider[String](listOfAllSuppliers)

  /* now the data rows */
  var suppDcIdList = createSuppDcIDDataView(suppDcIdldv, suppdcidcontainer)
  // add the dataView to the HTML container
  suppdcidcontainer.add(suppDcIdList)

  /** To create a store data view for each each DC */
  def createSuppIDDataView(ldp: ListDataProvider[String], tblWmc: WebMarkupContainer): DataView[String] = {
    var suppIDDataView = new DataView[String]("suppIdList", ldp) {

      @Override
      def populateItem(item1: Item[String]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme */
        val rowWmc = new WebMarkupContainer("suppidwmc")
        item1 add rowWmc

        val suppID = item1.getModelObject()
        val isEditable = false
        var oqMSCSettings = MSCompSettings(() => true, () => isEditable)

        var suppNum = textBox("suppliernum", VarModel(suppID), rowWmc, null, null)
        //ordQtyTxtBx.add(new PatternValidator("^(?=.+)(?:[1-9]\\d*|0)?(?:\\.\\d+)?$"))
        suppNum.isOldValReq_=(true)

        rowWmc.add(suppNum)

      }
    }

    suppIDDataView
  }

  def createSuppDcIDDataView(ldp: ListDataProvider[String], tblWmc: WebMarkupContainer): DataView[String] = {
    var suppDcIDDataView = new DataView[String]("suppdcIdList", ldp) {
      var dcsame = "0"
      @Override
      def populateItem(item1: Item[String]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme */
        val rowWmc = new WebMarkupContainer("suppdcidwmc")
        item1 add rowWmc

        val dcID = item1.getModelObject()
        val isEditable = false
        var oqMSCSettings = MSCompSettings(() => true, () => isEditable)
        val xy = if (dc.equals(dcsame)) "" else dc
        var dcNum = textBox("suppliedcrnum", VarModel(xy), rowWmc, null, null)
        //ordQtyTxtBx.add(new PatternValidator("^(?=.+)(?:[1-9]\\d*|0)?(?:\\.\\d+)?$"))
        dcNum.isOldValReq_=(true)

        rowWmc.add(dcNum)
        dcsame = dc

      }

    }

    suppDcIDDataView
  }

  /** To create a store data view for each each DC */
  def createDataViewforSupplier(ldp: ListDataProvider[PreOrderSupplierInfo], delDayEnty: PreOrderDelDatePeriodInfo, tblWmc: WebMarkupContainer, suppTableList: RepeatingView): DataView[PreOrderSupplierInfo] = {
    var dcStoreDataView = new DataView[PreOrderSupplierInfo]("suppList", ldp) {

      @Override
      def populateItem(item1: Item[PreOrderSupplierInfo]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record  
         and all its detail records e.g. even/odd color scheme */
        val rowWmc = new WebMarkupContainer("wmc4")
        item1 add rowWmc
        val currentday = new Date(System.currentTimeMillis())
        val suppEnty = item1.getModelObject()
        //  val isEditable =storeEnty.editable
        /*var utilGlue:Option[OMUtilGlue] = None 
        val bewBubpPrice = utilGlue.get.getBUBPPrice(sqaEntity.avg, suppEnty.suppNO, delDayEnty.salesDay, delDayEnty.delDayStore, delDayEnty.delDayStore)
        suppEnty.price_=(bewBubpPrice)*/
       
        if(!suppEnty.stateChange && suppEnty.price==0.0){
           var utilGlue: Option[OMUtilGlue] = None
        val con = RootApp.datasource.getConnection()
        
        try {
          val bewBubpPrice =(new PreOrderDistributionGlue).getBUBPPrice(artEnty.avg, suppEnty.suppNO, delDayEnty.delDayStore, currentday, delDayEnty.delDayStore, con)
         suppEnty.price_=(bewBubpPrice)
        } catch {
          case e: Exception => {
            //log.error(" OMXDReadGlue() => getArticles() operation is failed:" ,e)
            con.rollback()
            throw e
          }
        } finally {
          /* do finally operations */
          // utilGlue.get.closeStatements; 
         if (con != null) con.close()
        }
        }
        var oqMSCSettings = MSCompSettings(() => true, () => true)
        mainPage.getStoreDeldayCheck(delDayEnty,artEnty.flowType,mainPage.isAtrtOrderable)
        var ordQtyTxtBx = textBoxForSuppQty("suppQtyTxt", VarModel(suppEnty.qty, suppEnty.qty_=), rowWmc,tblWmc, suppEnty, delDayEnty, artEnty, suppTableList)

        var ordPriceTxtBx = textBoxForSuppQty("suppPriceTxt", VarModel(suppEnty.price, suppEnty.price_=), rowWmc,tblWmc, suppEnty, delDayEnty, artEnty, null)
        //ordQtyTxtBx.add(new PatternValidator("^(?=.+)(?:[1-9]\\d*|0)?(?:\\.\\d+)?$"))
        ordQtyTxtBx.isOldValReq_=(true)
        ordPriceTxtBx.isOldValReq_=(true)
        rowWmc.add(ordQtyTxtBx)
        rowWmc.add(ordPriceTxtBx)

      }

    }

    dcStoreDataView
  }
 
  def textBox[T](markupid: String, model: IModel[T], container: WebMarkupContainer, sqae: PreOrderStoreInfo, item: Item[PreOrderStoreInfo]): MSRichGenTextField[T] = {
    var textField = MSRichGenTextField(markupid, model, container) {

      if (markupid.equals("suppliernum")) {

        MSCompSettings(() => true, () => false)

      } else if (markupid.equals("suppliedcrnum")) {

        MSCompSettings(() => true, () => false)

      } else MSCompSettings(() => true, () => false)
    }

    if (markupid.equals("suppliernum")) {

      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1

    } else if (markupid.equals("dcnum")) {

      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1

    }

    textField
  }

  def textBoxForSuppQty[T](markupid: String, model: IModel[Float], container: WebMarkupContainer, container1: WebMarkupContainer, suppEnty: PreOrderSupplierInfo, delDateEnty: PreOrderDelDatePeriodInfo, artEnty: PreOrderArticleInfo, suppTableList: RepeatingView): MSRichGenTextField[_]= {
  var decmal=2
    if (markupid.equals("suppPriceTxt"))
   {
     decmal=4
   }
    var textField = MSRichGenTextField(markupid, FloatModel(model,decmal)) {

      if (markupid.equals("suppQtyTxt") || markupid.equals("suppPriceTxt")) {

        MSCompSettings(() => true, () => (!delDateEnty.isExported && mainPage.isAtrtOrderable && mainPage.isdeldayOrderable))

      } else MSCompSettings(() => true, () => false)
    }

    if (markupid.equals("suppQtyTxt") || markupid.equals("suppPriceTxt")) {

      textField.add(new AttributeModifier("tabindex", tabIndex + ""))

      tabIndex += 1

    }

    textField.setOutputMarkupId(true)
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        if(markupid.equals("suppPriceTxt")){
            target.add(textField)
        }else{
         
       // val oldValue = textField.oldVal.getOrElse(0).toString.toFloat

        

        val totalDcOty = delDateEnty.gettotalDcQty(suppEnty.dcNum).toFloat
        delDateEnty.suppsList.get(suppEnty.dcNum).get.map { ele => ele.qty=0 }
        suppEnty.qty_=(totalDcOty)
        
        target.add(container1)
        target.add(textField)

       
        }
        artEnty.stateChange = true
        suppEnty.stateChange = true
        delDateEnty.stateChange = true
         /* To set the save button enable status */
       if(delDateEnty.storesInfoList.filter(_.storeQty>0).size>0) mainPage.buttonPanel.setSaveBtnStatus(true, target)
 
      }

    })

    textField
  }

}