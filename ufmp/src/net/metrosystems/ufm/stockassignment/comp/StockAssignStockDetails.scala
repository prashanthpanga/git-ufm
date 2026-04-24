package net.metrosystems.ufm.stockassignment.comp

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ListBuffer, ListMap}
import scala.math.BigDecimal.{double2bigDecimal, javaBigDecimal2bigDecimal}
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.form.{AjaxCheckBox, AjaxSubmitLink}
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import org.apache.wicket.model.{IModel, Model}
import net.metrosystems.base.util.{DateUtil, StateChangeType}
import net.metrosystems.base.web.component.label.{MSCurrencyLabel, MSLabel}
import net.metrosystems.base.web.component.link.MSIndicatingAjaxSortLink
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.stockassignment.entity.{SplitEntity, StockAssignDCEntity, StockAssignStockDetailsEntity, StockAssignStockDetailsGlue, StockOrderEntity}
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.label.MSFloatLabel
import net.metrosystems.base.util.UFMLogger
import StockAssignStockDetails.log
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.ufm.ordermaintenance.entity.OMUtilGlue
import net.metrosystems.ufm.ordermaintenance.entity.OMUtilGlue

object StockAssignStockDetails {
	val log = UFMLogger.namedLog(classOf[StockAssignStockDetails].getCanonicalName())	
}

class StockAssignStockDetails(model: ModalWindow, id: String, parent: StockAssignDCPanel) extends Panel(id) {
  val form = new Form("SasdForm")
  add(form)
  //val PAGE_SIZE = 15
  val isHostoryData = parent.isHistoryData()
  val sasdGlue = new StockAssignStockDetailsGlue()
  val _masterList: ListBuffer[StockAssignStockDetailsEntity] = new ListBuffer()
  _masterList.appendAll(getEntityData)
  /* To know whether user is changed any orders or not, to set it in the DC entity */
  var isOrdersModified: Boolean = false

  /* Footer of the table, to show calculated values */
  /* ufmPrice is initialized to empty as it is not required to show average price */
  var orderQty = 0f; var ufmPrice = ""; var phyStock = 0f;
  var openStock = 0f; var assigned = 0f; var remQty = 0f; var ufmStock = 0f;
  val runCalc = doCalculate(_masterList)

  val sasdMainWmc = new WebMarkupContainer("sasdmainwmc")
  sasdMainWmc.setOutputMarkupId(true)
  form.add(sasdMainWmc)

  /* Create table header List */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  sasdMainWmc add createIndicatingAjaxLink("SelectLink", linkMap, classOf[Boolean])

  sasdMainWmc add createIndicatingAjaxLink("OrderNoLink", linkMap, classOf[Int])
  sasdMainWmc add createIndicatingAjaxLink("DeliveryDayLink", linkMap, classOf[Date])
  sasdMainWmc add createIndicatingAjaxLink("SuppNameLink", linkMap, classOf[String])
  sasdMainWmc add createIndicatingAjaxLink("SuppNoLink", linkMap, classOf[Int])

  sasdMainWmc add createIndicatingAjaxLink("OrderQuantityLink", linkMap, classOf[Float])
  sasdMainWmc add createIndicatingAjaxLink("UfmPriceLink", linkMap, classOf[Float])
  sasdMainWmc add createIndicatingAjaxLink("PhysicalStockLink", linkMap, classOf[Float])
  /*QC 21471*/
  //sasdMainWmc add createIndicatingAjaxLink("OpenStockLink", linkMap, classOf[Float])

  sasdMainWmc add createIndicatingAjaxLink("AssignedStockLink", linkMap, classOf[Float])
  sasdMainWmc add createIndicatingAjaxLink("RemainQuantityLink", linkMap, classOf[Float])
  sasdMainWmc add createIndicatingAjaxLink("UfmStockLink", linkMap, classOf[Float])

  /* To handle ajax links click operation*/
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        //Nothing to do with sorting       	
        target.add(sasdMainWmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Data provider for the table */
  var ldv = new ListDataProvider[StockAssignStockDetailsEntity](_masterList)

  /* Data view for the table */
  var sasdDataView = prepareDataView(ldv)
  sasdMainWmc.add(sasdDataView)

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareDataView(ldv: ListDataProvider[StockAssignStockDetailsEntity]): DataView[StockAssignStockDetailsEntity] = {
    var sasdDataView = new DataView[StockAssignStockDetailsEntity]("SASDTable", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[StockAssignStockDetailsEntity]) {
        val wmc = new WebMarkupContainer("wmc")
        val sasdEntity = item.getModelObject()
        val evenOddModel = new Model(if (item.getIndex() % 2 == 0) "even" else "odd")
        wmc.add(new AttributeModifier("class", true, evenOddModel))
        item.setOutputMarkupId(true)
        item add wmc

        /* Wicket binding and column binding value object */
        var cbActive = getAjaxCheckBox(wmc, "Select", VarModel(sasdEntity.isSelected, sasdEntity.isSelected_=))
        
        wmc.add(MSAjaxLink("omStockLink",
          (target: AjaxRequestTarget) => {
          val  selectedOrderEntity:StockAssignStockDetailsEntity = item.getModelObject()
          callToOmStockScreen(target, selectedOrderEntity)
          },
          (target: AjaxRequestTarget) => {
            target.appendJavaScript("$.unblockUI();")
          }
        ).add(getMSLabel("OrderNo", VarModel(sasdEntity.orderNo),sasdEntity)).setVisible(linkMap.get("OrderNoLink").get.isVisible))
       
        var lblDeliveryDay = getMSLabel("DeliveryDay", VarModel(sasdEntity.strDeliveryDay), sasdEntity)
        var lblSuppName = getMSLabel("SuppName", VarModel(sasdEntity.suppName), sasdEntity)
        var lblSuppNo = getMSLabel("SuppNo", VarModel(sasdEntity.suppNo), sasdEntity)
        var lblOrderQty = getMSFloatLabel("OrderQuantity", VarModel(sasdEntity.orderQuantity), 2, sasdEntity)
        var lblUfmPrice = getMSFloatLabel("UfmPrice", VarModel(sasdEntity.ufmPrice), 4, sasdEntity)
        var lblPhysicalStock = getMSLabel("PhysicalStock", VarModel(if(sasdEntity.physicalStock == None) "" else UFMUtils.RoundFloatOption(sasdEntity.physicalStock, 1)), sasdEntity)
        var lblOpenStock = getMSFloatLabel("OpenStock", VarModel(sasdEntity.openStock), 2, sasdEntity)
        var lblAssStock = getMSFloatLabel("AssignedStock", VarModel(sasdEntity.assignedStock), 2, sasdEntity)
        var lblRemQty = getMSFloatLabel("RemainQuantity", VarModel(sasdEntity.remainQuantity), 2, sasdEntity)
        var lblUfmStock = getMSLabel("UfmStock", VarModel(if(sasdEntity.giQty == None) "" else UFMUtils.RoundFloatOption(sasdEntity.giQty, 2)), sasdEntity)

      
        wmc.add(lblDeliveryDay.setVisible(linkMap.get("DeliveryDayLink").get.isVisible))
        wmc.add(lblSuppName.setVisible(linkMap.get("SuppNameLink").get.isVisible))
        wmc.add(lblSuppNo.setVisible(linkMap.get("SuppNoLink").get.isVisible))
        wmc.add(lblOrderQty.setVisible(linkMap.get("OrderQuantityLink").get.isVisible))
        wmc.add(lblUfmPrice.setVisible(linkMap.get("UfmPriceLink").get.isVisible))
        wmc.add(lblPhysicalStock.setVisible(linkMap.get("PhysicalStockLink").get.isVisible))
		/*QC 21471*/
        //wmc.add(lblOpenStock.setVisible(linkMap.get("OpenStockLink").get.isVisible))
        wmc.add(lblAssStock.setVisible(linkMap.get("AssignedStockLink").get.isVisible))
        wmc.add(lblRemQty.setVisible(linkMap.get("RemainQuantityLink").get.isVisible))
        wmc.add(lblUfmStock.setVisible(linkMap.get("UfmStockLink").get.isVisible))
      } //end of populateItem
    } //end of DataView

    //sasdDataView setItemsPerPage(PAGE_SIZE)
    sasdDataView
  } //end of creating a DataView. 
  
  /**
   * To show  Order Details in OM Stock Order  
   */
  def callToOmStockScreen(target: AjaxRequestTarget, entity:StockAssignStockDetailsEntity) {
    try {
      /* To remove the existing feedback msg if any */
      //parent.getMainPage.removeMsg(target)ms.showInfoMsg
     //if(entity.isSelected == true ){
      log.debug("OMSO Screen from STAS Screen Clicked")
      var filterEnty = OMFilterEntity(0, "", "", "",null, null,null, entity.orderNo.toString(),"","","","","","","")
       filterEnty = (new OMUtilGlue().getOmFiltList(filterEnty))
      var submitParameters: PageParameters = new PageParameters
      submitParameters.set("paramPUAR", filterEnty.puar)
      submitParameters.set("paramAssortment", filterEnty.assortment)   
      submitParameters.set("paramOrderType", RootAppConstants.STOC_TYP_UI)
      submitParameters.set("paramArtNos", entity.artNr)
      submitParameters.set("artno", if(parent.selFilterEnty.artNo == null) "" else parent.selFilterEnty.artNo)
      submitParameters.set("paramSubSysNr", parent.getArticleListPanel.selectedArticle.subSysNo)
      submitParameters.set("subsysno", if(parent.selFilterEnty.subSysNo == null) "" else parent.selFilterEnty.subSysNo)
      submitParameters.set("paramDc",  parent.selFilterEnty.selDC)
      submitParameters.set("paramOrdNos",filterEnty.ordNos)  
      submitParameters.set("awq",parent.selFilterEnty.artWithQuant)
      submitParameters.set("swq",parent.selFilterEnty.storesWithQuant)
      submitParameters.set("qg", if(parent.selFilterEnty.quantityGap == null) "" else parent.selFilterEnty.quantityGap)
      submitParameters.set("cut",parent.selFilterEnty.cutOffTime)
      submitParameters.set("remstkcriteria",if(parent.selFilterEnty.remStockCriteria == null) "" else parent.selFilterEnty.remStockCriteria)
      submitParameters.set("isAutoExp",parent.getMainPage.isAutoExpAllowed)
      submitParameters.set("varMerchGrp", if( parent.selFilterEnty.merchGrp == null) "" else parent.selFilterEnty.merchGrp)
      submitParameters.set("artdesc",  if(parent.selFilterEnty.artDesc == null) "" else parent.selFilterEnty.artDesc)
      submitParameters.set("isSTASFilter", true )
      submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
      submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
      submitParameters.set("od", parent.getMainPage.rootSession.dateFormat format parent.selFilterEnty.orderDay toString)
      submitParameters.set("ddsid", parent.selFilterEnty.deliveryDaySID)
      submitParameters.set("paramOrderDay", parent.getMainPage.rootSession.dateFormat format filterEnty.ordDay toString)
      submitParameters.set("paramDelDayFrom", parent.getMainPage.rootSession.dateFormat format filterEnty.delDayFrom toString)
      submitParameters.set("paramDelDayUntil", parent.getMainPage.rootSession.dateFormat format filterEnty.delDayFrom toString)
      submitParameters.set("pid", parent.selFilterEnty.projektID)
      submitParameters.set("pageNo",parent.getMainPage.stockAssignArtList.artListDataView.getCurrentPage )
      submitParameters.set("deldaydc", parent.getMainPage.rootSession.dateFormat format parent.selFilterEnty.delDayDc.get toString)     
    //To differentiate whether it is from main screen or from filter 
    log.info("submitparameter In Stock Assignemnt Screen  while navigate to OMSOScreen   screen: " + submitParameters)
     val url = urlFor(classOf[OMScreen], submitParameters)
         target.appendJavaScript("window.location='" + url + "';")

    } catch {
      case e: Throwable => log.error("OMSOScreen  Launch Is Failed:" ,e)
    }
  } //end of OMSO Screen 

  
  

  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: StockAssignStockDetailsEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = (
        this.add(if (entity.isSelected) getBlueAttModifier() else getRedAttModifier()))
    }

    msLbl
  } //getMSLabel

//  def getMSCurrencyLabel[T](wid: String, model: IModel[BigDecimal], entity: StockAssignStockDetailsEntity): MSCurrencyLabel = {
//    var msLbl = new MSCurrencyLabel(wid, model) {
//      override def onConfigure() = (
//        this.add(if (entity.isSelected) getBlueAttModifier() else getRedAttModifier()))
//    }
//
//    msLbl
//  } //getMSLabel
  
  /**
   * To get the getMSFloatLabel
   */
  def getMSFloatLabel(wid: String, model: IModel[Float], decPoints: Int, entity: StockAssignStockDetailsEntity): MSFloatLabel = {
    var msLbl = new MSFloatLabel(wid, model, decPoints) {
      override def onConfigure() = {
        super.onConfigure()
        this.add(if (entity.isSelected) getBlueAttModifier() else getRedAttModifier())
    }
    }

    msLbl
  } //getMSFloatLabel
  
  /**
   * To get the getMSFloatLabel
   */
  def getMSFloatLabel(wid: String, model: IModel[Float], decPoints: Int): MSFloatLabel = MSFloatLabel(wid, model, decPoints)
  
  /**
   * To do check box selection operation.
   */
  def doSelectOperation(target: AjaxRequestTarget) = {
    isOrdersModified = true
    doCalculate(_masterList)
    target.add(sasdMainWmc)
  } //end of doSelectOperation

  /**
   * To create the AjaxCheckBox componet, set the visibility and add it to the given container.
   */
  def getAjaxCheckBox[Boolean](container: WebMarkupContainer, wid: String, model: IModel[java.lang.Boolean]): AjaxCheckBox = {
    val cbAjax: AjaxCheckBox = new AjaxCheckBox(wid, model) {
      override protected def onUpdate(target: AjaxRequestTarget) = {
        doSelectOperation(target)
      }
      override protected def onConfigure() = {
        /* For history data user can not change orders */
        this.setEnabled(!isHostoryData)
      }
    } //end of AjaxCheckBox					
    container.add(cbAjax)
    cbAjax
  } //end of getAjaxCheckBox

  /* Caption, which has to be shown on header part of the dialog
	 * @tobeDone this caption has to be build dynamically in parent class.  
	 */
  var sasdCaption = new MSLabel("SASDCaption", VarModel(parent.getModelTitle()))
  sasdMainWmc add sasdCaption

  val lblOrderQtySum = getMSFloatLabel("OrderQuantitySum", VarModel(orderQty), 2)
  val lblUfmPriceSum = new MSLabel("UfmPriceSum", VarModel(ufmPrice))
  val lblPhySotckSum = getMSFloatLabel("PhysicalStockSum", VarModel(phyStock), 2)
  val lblOpenStockSum = getMSFloatLabel("OpenStockSum", VarModel(openStock), 2)
  val lblAssStockSum = getMSFloatLabel("AssignedStockSum", VarModel(assigned), 2)
  val lblRemQtySum = getMSFloatLabel("RemainQuantitySum", VarModel(remQty), 2)
  val lblUfmStockSum = getMSFloatLabel("UfmStockSum", VarModel(ufmStock), 2)
  
  lblOrderQtySum.setOutputMarkupId(true)
  lblUfmPriceSum.setOutputMarkupId(true)
  lblPhySotckSum.setOutputMarkupId(true)
  lblOpenStockSum.setOutputMarkupId(true)
  lblAssStockSum.setOutputMarkupId(true)
  lblRemQtySum.setOutputMarkupId(true)
  lblUfmStockSum.setOutputMarkupId(true)

  sasdMainWmc add new MSLabel("SelectSum", VarModel(""))
  sasdMainWmc add new MSLabel("OrderNoSum", VarModel(""))
  sasdMainWmc add new MSLabel("DeliveryDaySum", VarModel(""))
  sasdMainWmc add new MSLabel("SuppNameSum", VarModel(""))
  sasdMainWmc add lblOrderQtySum
  sasdMainWmc add lblUfmPriceSum
  sasdMainWmc add lblPhySotckSum
  /*QC 21471*/
  //sasdMainWmc add lblOpenStockSum
  sasdMainWmc add lblAssStockSum
  sasdMainWmc add lblRemQtySum
  sasdMainWmc add lblUfmStockSum  

  /**
   * To respond OK button
   */
  var okButton = new AjaxSubmitLink("ok", form) {
    override def onSubmit(target: AjaxRequestTarget, form: Form[_]) {
      super.onSubmit()
      onExecute(target)
    }
    override def onError(target: AjaxRequestTarget, form: Form[_]) = {
      target.appendJavaScript("$.unblockUI();")
    }
    override protected def onConfigure() = {
      setEnabled(!parent.isHistoryData())
    }
    
    override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
      super.updateAjaxAttributes(attributes)
      attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
    }
  }
  form.add(okButton)

  /**
   * do onExecute and close the dialog
   */
  def onExecute = (target: AjaxRequestTarget) => {
    try {
      /* Prepare the selected list of stock orders and update the selected DC Entity.*/
      var selDCEnty = parent.selectedDCEntity
      //log.debug("Selected DC Entity: "+selDCEnty)

      /* Capture the selected entities, and update the remQty of DC (and article) */
      var selOrderLi = new ListBuffer[StockOrderEntity]()
      _masterList.filter(_.isSelected).foreach(sasdEnty => {
        var selOrdEnty = new StockOrderEntity(ArtVarGeb(sasdEnty.artNr, sasdEnty.varNr, sasdEnty.gebiNr),
          sasdEnty.dcNr, /*QC19351 sasdEnty.vlHLfd */ 0, sasdEnty.vorbestArtId, sasdEnty.tid, sasdEnty.orderNo, sasdEnty.deliveryDay,
          sasdEnty.suppNo, sasdEnty.orderQuantity, (if (sasdEnty.physicalStock == None) Float.NaN else sasdEnty.physicalStock.get),
          sasdEnty.assignedStock, /*QC19351 sasdEnty.nnbp */ 0f, sasdEnty.ordArtId, true)
        selOrdEnty.setChangeType(StateChangeType.ADD)
        selOrderLi.append(selOrdEnty)
      })

      /** To set the calcRequired status in selected DC entity */
      setCalcRequiredStatus(selOrderLi, selDCEnty)

            
      /* Capture the state of a selected order in DC */
      selDCEnty.orderList.foreach(existOrdEnty => {      	      	
      	if (!isOrderExists(selOrderLi, existOrdEnty.ordNo)) {
      		/* existing order is de-selected */      		      	
          if (existOrdEnty.getChangeType == StateChangeType.ADD) {            
          	/* de-selected and it is having ADD status */
            selDCEnty.orderList.-=(existOrdEnty)            
          } else {
            existOrdEnty.isSelected_=(false)
            setOrderDistQty(existOrdEnty, selDCEnty)
            existOrdEnty.setChangeType(StateChangeType.DELETE)
          }          
        } else {
        	existOrdEnty.isSelected_=(true)
          if (existOrdEnty.getChangeType == StateChangeType.DELETE) 
          	existOrdEnty.setChangeType(StateChangeType.NONE)
        }                
      })      
      
      /* Remaining newly selected orders will be added with StateChangeType ADD */
      selOrderLi.foreach(selOrder => {
        if (!isOrderExists(selDCEnty.orderList, selOrder.ordNo)) {
          /* Get the new split entities, either from MD or for existing store of that DC */
          selDCEnty.ordStMap.+=(selOrder.ordNo -> getSplitEntitesForNewOrder(selDCEnty, selOrder))
          selOrder.isSelected_=(true)
          selDCEnty.orderList.append(selOrder)
        }
      })
      
      /* Set the + sign for remstock if required */
      setRemStockStatusSymbol(selDCEnty)

      /* Recalculate the calculation fields of an article entity */
      parent.getArticleListPanel.selectedArticle.evaluateCalcFields()
      /* update the article/parent table with new changes */
      //      target.add(parent.getArticleListPanel.mainwmc)
      /* Populate the dc/child records of a selected Article */
      parent.getArticleListPanel.populateChildRecords(target, parent.getArticleListPanel.selectedArticle)
//      target add parent.getArticleListPanel
      
      parent.setSaveButtonStatus(true, target)
      /* To set the state change type of a selected article */
      parent.getArticleListPanel.selectedArticle.setChangeType(StateChangeType.UPDATE)

      /* To check the status of change type, remove this later */
      selDCEnty.orderList.foreach(ele => {
      	var selectedStatus = "()";	if(ele.isSelected) selectedStatus = "(X)";
      	log.debug(ele.ordNo + selectedStatus + ele.getChangeType + "  DistQty:" + ele.distQty)})      
      selDCEnty.ordStMap.foreach(mapEle => {
        log.debug(mapEle._1 + "  " + mapEle._2.foldLeft(0f)((splitsAssQty, spEnt) => splitsAssQty + (spEnt.dist1 + spEnt.dist2 + spEnt.dist3 + spEnt.dist4)))})
      /* end of check prints */  

      /* Get the total assigned qty only when the stock is distributed to this article only from all selected orders */
      var assQtyToArt = getAssignedQty(selDCEnty, selOrderLi)

      /* If orders are changed, QC_14170 related fix */
      if (selDCEnty.isCalcRequired) {
        var totalAssQty = selDCEnty.stEntities.foldLeft(0f)((assQty, stEnty) => (assQty + stEnty.assQty))
        log.info("TotalAssQty:" + totalAssQty + " AssQtyToArt:" + assQtyToArt + " RemQty" + remQty)
        log.info("totalAssQty - (assigned + remQty):" + (totalAssQty - (assQtyToArt + remQty)))
        if ((assQtyToArt + remQty) < totalAssQty) {
          log.info("Rem Stock is not enough to distribute the store assigned quantities, show store view")
          parent.getMainPage.showInfoMsg(parent.getMainPage.getKeyVal("remStockNotEnough") + (totalAssQty - (assQtyToArt + remQty)), target)
          /* Orders are chenged so we need to set the status of all stores to update, before call the calculation */
          parent.getArticleListPanel.selectedArticle.setStoreUpdateStatus()
          parent.launchStorePanel(target)
        } else {
          if ((selDCEnty.wishQty > selDCEnty.assQty) && (selDCEnty.wishQty <= (assQtyToArt + remQty))) {
            /* Automatic distribution has to be done and do calculate for DC, the total available qty is sufficient for store wish */
            log.info("Automatic DC distibution[Total available qty is sufficient for store wish], Wish:" + selDCEnty.wishQty + " Assigned:" + selDCEnty.assQty)
            selDCEnty.assQty_=(selDCEnty.wishQty)
            /* Run the dc calculation, with newly assigned quantity */
            parent.doRunDCCalculation(target)            
          } else if ((selDCEnty.wishQty > selDCEnty.assQty) && (selDCEnty.wishQty > (assQtyToArt + remQty))) {
            /* Automatic distribution has to be done and do calculate for DC */
            log.info("Automatic  DC distibution [Total available qty is not sufficient for store wish], Wish:" + selDCEnty.wishQty + " Assigned:" + selDCEnty.assQty)
            selDCEnty.assQty_=(selDCEnty.assQty + remQty)
            /* Run the dc calculation, with newly assigned quantity */
            parent.doRunDCCalculation(target)
          } else {
            log.info("Rem Stock is enough to distribute the store assigned quantities, show article view")
            /* Orders are chenged so we need to set the status of all stores to update, before call the calculation */
            parent.getArticleListPanel.selectedArticle.setStoreUpdateStatus()
            /* Run calc routine at store level, if the assigned quantity is sufficient */
            parent.getMainPage.doCalculate(target, false)
          }

          /* As calc is already done, set the calc status of that DC is false */
          selDCEnty.isCalcRequired_=(false)
          parent.getArticleListPanel.selectedArticle.dcEntities.map(_.evaluateCalcFields())
          parent.getArticleListPanel.selectedArticle.evaluateCalcFields()
          /* To view the updated values 
			     target.add(parent.getArticleListPanel.mainwmc)
			     target.add(parent.dcwmc)*/
        } //end of available stock check.
      } //end of orders changed status

      log.debug("The order selection modified status:" + selDCEnty.isCalcRequired)
      /* close the model window */
      model.close(target)
    } catch {
      case e: Throwable => log.debug("",e)
    }
  }//end of onExecute
  
  /**
   * To know whether the given order number is exists in a given list.
   */
  def isOrderExists(lbStockOrderEnty: ListBuffer[StockOrderEntity], orderNo: Int): Boolean = {
    lbStockOrderEnty.filter(_.ordNo == orderNo).size > 0
  }

  /**
   * To get the assigned quantity for an article of a selected orders.
   */
  def getAssignedQty(selDCEnty: StockAssignDCEntity, selOrds: ListBuffer[StockOrderEntity]): Float = {
    var assQty = 0f
    selOrds.foreach(selOrd => {
      assQty = assQty + selDCEnty.ordStMap.getOrElse(selOrd.ordNo, new ListBuffer[SplitEntity]()).foldLeft(0f)(_ + _.dist1)
    })
    assQty
  } //end of getAssignedQty

  /**
   * To know whether the orders are changed by the user or not.
   */
  def setCalcRequiredStatus(selOrds: ListBuffer[StockOrderEntity], dcEnty: StockAssignDCEntity): Unit = {
    var isCalcReq = false
    if (isOrdersModified && !dcEnty.isCalcRequired) {
      /* Remaining newly selected orders will be added with StateChangeType ADD */
      selOrds.foreach(selOrder => {
        if (orderChanged(dcEnty.orderList, selOrder.ordNo)) {
          isCalcReq = true
        }
      })

      if (!isCalcReq && (selOrds.size < dcEnty.orderList.filter(_.isSelected).size)) {
        isCalcReq = true
      }

      if (!dcEnty.isCalcRequired && isCalcReq) {
        dcEnty.isCalcRequired_=(isCalcReq)
      }
    } //end of check box selection check.  	
  }

  /**
   * To know whether the given order number is exists in a given list.
   * In any one of the following scenarios is true it will return true. 
   * 1. Earlier the given order is not selected 
   * 2. The given order is selected newly 
   */
  def orderChanged(lbDcStkOrds: ListBuffer[StockOrderEntity], selOrdNo: Int): Boolean = {
    ((lbDcStkOrds.filter(ele => (ele.ordNo == selOrdNo && ele.isSelected == false)).size > 0) ||
      (lbDcStkOrds.filter(ele => (ele.ordNo == selOrdNo)).size == 0))
  }

  /**
   * If any order is de-selected, already distributed quantity to the stores has to be removed
   * from the existing value of an order
   */
  def setOrderDistQty(existOrdEnty: StockOrderEntity, selDCEnty: StockAssignDCEntity): Unit = {
    var lbSpEnty = selDCEnty.ordStMap.getOrElse(existOrdEnty.ordNo, new ListBuffer())
    val totalAssQty = lbSpEnty.foldLeft(0f)((splitsAssQty, spEnt) => splitsAssQty + (spEnt.dist1 + spEnt.dist2 + spEnt.dist3 + spEnt.dist4))
    existOrdEnty.distQty_=(existOrdEnty.distQty - totalAssQty)
  }

  /**
   * To set the + status symbol for remaining stock, if any order is available of selection.
   */
  def setRemStockStatusSymbol(selDCEnty: StockAssignDCEntity) = {
    try {
      selDCEnty.canSelAddlStock_=(false)
      val selDate = DateUtil.toUtilDate(parent.getDCDeliveryDate())
      if(_masterList.filter(_.isSelected == false).size > 0) selDCEnty.canSelAddlStock_=(true)
    } catch {
      case e: Exception => log.error("setRemStockStatusSymbol is failed: " ,e)
    } //end of try.
  } //end of setRemStockStatusSymbol    

  /**
   * To know whether the given order exists in ordStMap,
   * Note:- If the order is not exists in orderList it might exists in ordStMap,
   * to maintain the tid of existing records this is necessary.
   */
  def isOrderExistsInMap(dcEnty: StockAssignDCEntity, orderEnty: StockOrderEntity): Boolean = dcEnty.ordStMap.get(orderEnty.ordNo) != None

  def getExistingSplit(stHierLfd: Int, dcEnty: StockAssignDCEntity, orderEnty: StockOrderEntity): Option[SplitEntity] = {
    var existSpEnty: Option[SplitEntity] = None
    existSpEnty = dcEnty.ordStMap.get(orderEnty.ordNo).get.find(_.storeId == stHierLfd)
    existSpEnty
  }

  /**
   * To get the split entities list buffer for a selected article.
   */
  def getSplitEntitesForNewOrder(dcEnty: StockAssignDCEntity, orderEnty: StockOrderEntity): ListBuffer[SplitEntity] = {
    /* To get the list of split entities, of stores which are available in that DC 
  	 * with zero assigned quantities */
    var lbNewSplitEnty = new ListBuffer[SplitEntity]()

    /* The tid of order entity will become tid_lief of split entity, that is distribution record 2nd table.*/
    if (isOrderExistsInMap(dcEnty, orderEnty)) {
      dcEnty.stEntities.foreach(stEnty => {
        var existSpEntyOption = getExistingSplit(stEnty.hier_lfd, dcEnty, orderEnty)
        if (existSpEntyOption != None) {
          var existSpEnty = existSpEntyOption.get
          /* To get the existing tid of a record, we fetched from ordStMap */
          lbNewSplitEnty.append(SplitEntity(stEnty.hier_lfd, 0f, 0f, 0f, 0f, existSpEnty.tid, orderEnty.tid))
        } else {
          lbNewSplitEnty.append(SplitEntity(stEnty.hier_lfd, 0f, 0f, 0f, 0f, -1, orderEnty.tid))
        }
      })
    } else {
      dcEnty.stEntities.foreach(stEnty => { lbNewSplitEnty.append(SplitEntity(stEnty.hier_lfd, 0f, 0f, 0f, 0f, -1, orderEnty.tid)) })
    } //end of existing order in ordStMap check.

    lbNewSplitEnty
  } //end of getSplitEntitesForNewOrder

  /**
   * To respond cancel button
   */
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form ) 

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
//    target.add(parent.getArticleListPanel)
//    target.add(this)
//    ***it is handled in onClose of window closing callback fucntion
//    target.appendJavaScript("var txtfield=$('input.[tabIndex=" + parent.getArticleListPanel.currArtOnPaginatorIndex + "]');$(txtfield).click();")
    model.close(target)
  }

  /**
   * To prepare the calculated record at end to the list.
   * @tobeDone this has to be addressed/refined once the actual data is ready.
   */
  def doCalculate(liToCalc: ListBuffer[StockAssignStockDetailsEntity]): Unit = {
    try {
      /* ufmPrice is initialized as empty as it is not required to show average price */
      orderQty = 0f; ufmPrice = ""; phyStock = 0f;
      openStock = 0f; assigned = 0f; remQty = 0f; 
      ufmStock =0f;
      
      for (ele <- liToCalc; if ele.isSelected) {
        orderQty = (orderQty + ele.orderQuantity)
        /* 	average ufmPrice is not required to show
	  		ufmPrice = (ufmPrice + ele.ufmPrice) */

        /* The phy stock float value might be NaN, check it if it is NaN add zero */
        if (ele.physicalStock == None) phyStock = (phyStock + 0f)
        else phyStock = (phyStock + ele.physicalStock.get)

        openStock = (openStock + ele.openStock)
        assigned = (assigned + ele.assignedStock)
        remQty = (remQty + ele.remainQuantity)
        ufmStock =(ufmStock + ele.giQty.get)
      } //end of for	
      /* 	average ufmPrice is not required to show
	  	if(ufmPrice > 0f) ufmPrice = (ufmPrice/liToCalc.view.filter(_.isSelected).size)*/
      log.debug("orderQty:" + orderQty + ": ufmPrice:" + ufmPrice + ": phyStock:" +
        phyStock + ": openStock:" + openStock + ": assigned:" + assigned + ": remQty:" + remQty + ":ufmStock:" + ufmStock)
    } catch {
      case e: Exception => log.debug("" ,e)
    } //end of try
  } //end of doCalculate

  /**
   * To get the entity data from the DB
   */
  def getEntityData(): ListBuffer[StockAssignStockDetailsEntity] = {
    
    var entityData: ListBuffer[StockAssignStockDetailsEntity] = new ListBuffer()
    try {
      //val paramLi = parent.getStockDetailsParams()
      entityData.++=:(sasdGlue.getStockDetails(parent.getStockDetailsParams(), parent.selFilterEnty))
      val selDCEnty = parent.selectedDCEntity
      
      /* val existOrdLi = selDCEnty.orderList.map(_.ordNo).toList */
      
      /* Set the status of a check box based on the, existing order list in the current DC */
      entityData.foreach(ele => {
        if (isSelectedOrder(ele._orderNo)) {
          ele.isSelected_=(true)
        } else {
          ele.isSelected_=(false)
        }
        /* To set the display date format dd.MM.yyyy, from date object displayed field */
        ele.strDeliveryDay_=(DateUtil.getDisplayDate(ele.deliveryDay))
      })
    } catch {
      case e: Exception => log.error("Fetching  data is failed:" ,e)
    }
    entityData
    /* Show all orders which are distributed even if remaining stock is zero and all other orders having remaining stock > 0 */
    entityData.filter(a => (isOrderExistsInOrdStMap(a.orderNo)) || (a._remainQuantity > 0 && !isOrderExistsInOrdStMap(a.orderNo)))
    
  }//end of getEntityData

  /**
   * To check whether the given order is selected order in existing DC entity or not.
   */
  def isSelectedOrder(ordNo: Int): Boolean = {  	
    parent.selectedDCEntity.orderList.filter(ele => ele.ordNo == ordNo && ele.isSelected).size > 0
  }
  
  /**
   * To check whether the given order is present in Order Store Relation Map.
   */
  def isOrderExistsInOrdStMap(ordNo: Int): Boolean = {
    parent.selectedDCEntity.ordStMap.get(ordNo).getOrElse(new ListBuffer()).size > 0
  }

  /**
   * To set the blue color font to selected row.
   */
  def getBlueAttModifier(): AttributeModifier = {
    var style = "color:blue;"
    new AttributeModifier("style", new Model[String](style))
  }

  /**
   * To set the red color font to unselected row.
   */
  def getRedAttModifier(): AttributeModifier = {
    var style = "color:red;"
    new AttributeModifier("style", new Model[String](style))
  }
  /**
   * To get the remaining quantity for each dc.
   */
  def getDcRemQty(ordLi: List[StockOrderEntity]): Float = {
    var remQty = 0f
    ordLi.foreach(ele => {
      ele.phyQty.isNaN() match {
        case true => { remQty += (ele.ordQty - ele.distQty) }
        case _ => {
          if (ele.phyQty == 0) {
            remQty += 0f
          } else {
            remQty += (ele.phyQty - ele.distQty)
          }
        }
      }
    })
    log.debug("In getDcRemQty: " + remQty)
    remQty
  } //end of getDcRemQty	
  
  def getDcUfmStock(ordLi: List[StockOrderEntity]): Float = {
    var ufmStock = 0f
    ordLi.foreach(ele => {
      ele.phyQty.isNaN() match {
        case true => { ufmStock += 0f}
        case _ => {
            ufmStock += (ele.phyQty - ele.giQty)
 
        }
      }
    })
    log.debug("In getDcUfmStock: " + ufmStock)
    ufmStock
  } //end of getDcUfmStock
  
}//end of class.