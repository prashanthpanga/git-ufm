package net.metrosystems.ufm.stockassignment.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{HashMap, ListBuffer, ListMap}
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import org.apache.wicket.ajax.{AjaxEventBehavior, AjaxRequestTarget}
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.{CheckBox, Form}
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.{RootApp, RootAppConstants}
import net.metrosystems.base.web.behavior.{TableClickSelectionBehavior, TableHighlightBehavior}
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.base.web.component.label.{MSCurrencyLabel, MSLabel}
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.ufm.stockassignment.entity.{StockAssignDCEntity, StockAssignStockDetailsGlue, StockAssignStoreEntity}
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.model.IModel
import net.metrosystems.base.util.StateChangeType
import org.apache.wicket.AttributeModifier
import net.metrosystems.ufm.common.util.UFMUtils.{getDefaultAttModifier, getGreenBoldAttModifier}
import net.metrosystems.base.web.component.label.MSFloatLabel
import net.metrosystems.base.util.UFMLogger
import StockAssignDCPanel.log
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.base.web.component.textfield.CurrencyFieldValidator
import net.metrosystems.base.web.component.textfield.CurrencyPatternFieldValidator
import net.metrosystems.ufm.stockassignment.entity.StockAssignDCEntity

/* Companion object */
object StockAssignDCPanel {
  val redCircle = new ContextRelativeResource("img/icons/red-circle.png")
  val greenCircle = new ContextRelativeResource("img/icons/green-circle.png")
  val greenPlus = new ContextRelativeResource("img/icons/edit_add.png")
  val log = UFMLogger.namedLog(classOf[StockAssignDCPanel].getCanonicalName())	
}

/* Companion class */
class StockAssignDCPanel(id: String, dcmasterList: ListBuffer[StockAssignDCEntity], mainPage: StockAssignmentScreen) extends StockAssignArtDCBasePanel(id) {
  this.setOutputMarkupId(true)

  val selFilterEnty = mainPage.getSelFilterEntity()
  val isSunConForLeadTimeCorr = RootApp.isSunLeadTimeCorr
  val bbxdLeadTime = RootApp.bbxdLeadTime
  val sasdGlue = new StockAssignStockDetailsGlue()
  val _dcmasterList: ListBuffer[StockAssignDCEntity] = new ListBuffer()
  _dcmasterList.appendAll(dcmasterList.sortWith((a, b) => (a._dcno < b._dcno)))

  /* To capture the selected entity, in DC table, initial is head entity*/
  var selectedDCEntity: StockAssignDCEntity = if (dcmasterList != null && dcmasterList.size > 0) dcmasterList.head else null

  /* This will be used in store details panel */
  var storeArticleLblInfo = ""

  /* Create the form */
  val stockAssignDCForm = new Form("stockAssignDCForm")
  this add (stockAssignDCForm)

  val dcwmc = new WebMarkupContainer("dcwmc")
  dcwmc.setOutputMarkupId(true)
  stockAssignDCForm.add(dcwmc)

  /* Create Header List
  * The Header is created by adding AJAX Links to a WebMarkupContainer
  * Additionally we add the IDs of the Links to a ListMap
  * This ListMap is later used during the population of the data to decide if the column shall be visible or not
  * If the Header column is visible then the data column shall also be visible
  * and the other way round */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  dcwmc add createIndicatingAjaxLink("dcnoLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("dcLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("orderfactorLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("storequantityLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("assignedstockquantityLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("quantitygapLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("availablestockLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("ufmstockLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("nfpLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("sperrStatusLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
     * sorting has been done */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val result = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear the existing list, qc_13611 */
        dcmasterList.clear(); dcmasterList.appendAll(_dcmasterList); _dcmasterList.clear();

        /* Define the algoritham for sorting*/
        var sortingAlg = this.getId() match {
          case ("dcnoLnk") if ascendingSort => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.dcno < a2.dcno) true else false
          case ("dcnoLnk") => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.dcno > a2.dcno) true else false
          case ("dcLnk") if ascendingSort => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.dc < a2.dc) true else false
          case ("dcLnk") => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.dc > a2.dc) true else false
          case ("orderfactorLnk") if ascendingSort => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.moq < a2.moq) true else false
          case ("orderfactorLnk") => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.moq > a2.moq) true else false
          case ("storequantityLnk") if ascendingSort => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.wishQty < a2.wishQty) true else false
          case ("storequantityLnk") => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.wishQty > a2.wishQty) true else false
          case ("assignedstockquantityLnk") if ascendingSort => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.assQty < a2.assQty) true else false
          case ("assignedstockquantityLnk") => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.assQty > a2.assQty) true else false
          case ("quantitygapLnk") if ascendingSort => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.quantityGap < a2.quantityGap) true else false
          case ("quantitygapLnk") => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.quantityGap > a2.quantityGap) true else false
          case ("availablestockLnk") if ascendingSort => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.remQty < a2.remQty) true else false
          case ("availablestockLnk") => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.remQty > a2.remQty) true else false
          case ("ufmstockLnk") if ascendingSort => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.ufmStock < a2.ufmStock) true else false
          case ("ufmstockLnk") => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.ufmStock > a2.ufmStock) true else false

          case ("nfpLnk") if ascendingSort => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.nfp < a2.nfp) true else false
          case ("nfpLnk") => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.nfp > a2.nfp) true else false
          case ("sperrStatusLnk") if ascendingSort => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.sperrStatus < a2.sperrStatus) true else false
          case ("sperrStatusLnk") => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => if (a1.sperrStatus > a2.sperrStatus) true else false
          case _ => (a1: StockAssignDCEntity, a2: StockAssignDCEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _dcmasterList.appendAll(dcmasterList.sortWith(sortingAlg))

        /* Now add or replace the dataview, and by doing this the newly created sorted list will be taken. */

//        dcwmc.addOrReplace(stAssignDCView.getParent)

        /* tell the AJAX request target to render the container anew */
        target.add(dcwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Create the data view for DC Entities */
  var ldv = new ListDataProvider[StockAssignDCEntity](_dcmasterList)
//  def createDataView(ldv: ListDataProvider[StockAssignDCEntity]): DataView[StockAssignDCEntity] = {
    val stAssignDCView = new DataView[StockAssignDCEntity]("dcList", ldv) {
      val serialVersionUID = 1L
      @Override
      def populateItem(item: Item[StockAssignDCEntity]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
	       * this is necessary if one needs to do something which shall effect a master record
	       * and all its detail records e.g. even/odd colorscheme  */
        val wmc = new RowWMC("wmc", item)
        item add wmc

        /* To capture the selected row/object in the dc block */
        item.add(new AjaxEventBehavior("onclick") {
          def onEvent(target: AjaxRequestTarget) {
            /* Get the currently selected StockAssignDCEntity, as a selected dc entity */
            selectedDCEntity = item.getDefaultModel().getObject().asInstanceOf[StockAssignDCEntity]
          }
        })

        /* Get the model object */
        val stockAssignDCEntity = item.getModelObject()

        /* Creating columns for the master record in the dc table.
	       * dummy columns are necessary, as some columns will have no values in the master record,
	       * but it is needed to be able to hide and show the columns */
        wmc.add(getMSLabel("dcno", VarModel(stockAssignDCEntity.dcno), stockAssignDCEntity))
        wmc.add(getMSLabel("dc", VarModel(stockAssignDCEntity.dc), stockAssignDCEntity))
        wmc.add(new MSLabel("sperrStatus", VarModel(if(stockAssignDCEntity.sperrStatus == 2) "2" else "")).setVisible(linkMap.get("sperrStatusLnk").get.isVisible))
        wmc.add(getMSLabel("orderfactor", VarModel(stockAssignDCEntity.moq), stockAssignDCEntity))
        wmc.add(new CheckBox("orderfactorchk", VarModel(stockAssignDCEntity.orderFactor, stockAssignDCEntity.orderFactor_=)))

        val boxVarModel =  if(RootApp.sqsBoxCap(selFilterEnty.puar.toInt).equalsIgnoreCase("1") && stockAssignDCEntity.orderFactor == true && stockAssignDCEntity.kgPiece ==1) {
       
        VarModel(if (stockAssignDCEntity.moq !=0.0)UFMUtils.getTwoDicimal1(stockAssignDCEntity.wishQty/stockAssignDCEntity.moq) else UFMUtils.getTwoDicimal1(stockAssignDCEntity.wishQty))}
        else VarModel(UFMUtils.getTwoDicimal1(stockAssignDCEntity.wishQty)) 
        val dcPanelLink = MSAjaxLink("callDCPanelLnk",
          (target: AjaxRequestTarget) => {
            /* Now show StoreScreen Panel and afterwards hide the article and DC block
               by retrieve data for the store panel for the selected article */
            if (getArticleListPanel.selectedArticle != null) {
              selectedDCEntity = item.getModelObject()
              launchStorePanel(target)
            } else {
              log.debug("Select the article from the list of available onces, before launching the store details view")
            } //end of article selection check.
          }, //end of onClick
          (target: AjaxRequestTarget) => {
            target.appendJavaScript("$.unblockUI();")
          }
          //override protected def getAjaxCallDecorator() = new BlockUIDecorator(true)
        )
        dcPanelLink.add(getMSFloatLabel("storequantity", boxVarModel, 2, stockAssignDCEntity))
          wmc.add(dcPanelLink)
        
        
        
       //   dcContainer.add(getMSFloatLabel("storequantity", boxVarModel, 2, stockAssignDCEntity)) 
        
        var assQtyMSCSettings = (MSCompSettings(() => true, () => (if(mainPage.pushthrough) false else if(mainPage.isHistoryData) false else true)))

      if (RootApp.sqsBoxCap(selFilterEnty.puar.toInt).equalsIgnoreCase("1") && stockAssignDCEntity.orderFactor == true && stockAssignDCEntity.kgPiece==1) {
        val dcMoq = stockAssignDCEntity.moq
        if (stockAssignDCEntity.assQty > 0) {
          if (dcMoq != 0.0) {
            stockAssignDCEntity.assQtyTemp_=(stockAssignDCEntity.assQty / dcMoq)
          } else {
            // handle division by zero error case
            stockAssignDCEntity.assQtyTemp_=(stockAssignDCEntity.assQty)
          }
        } else stockAssignDCEntity.assQtyTemp_=(stockAssignDCEntity.assQty)
        var assQtyTxt = textBox("assignedstockquantity", stockAssignDCEntity.assQty, stockAssignDCEntity.assQty_=, classOf[Float], item, assQtyMSCSettings, VarModel(stockAssignDCEntity.assQtyTemp, stockAssignDCEntity.assQtyTemp_=), wmc)
        wmc.add(assQtyTxt.add(
          new AjaxEventBehavior("onfocus") {
            def onEvent(target: AjaxRequestTarget) {
              /* Get the currently selected StockAssignDCEntity, as a selected dc entity */
              selectedDCEntity = item.getDefaultModel().getObject().asInstanceOf[StockAssignDCEntity]
            }
          }))
      } else {
        var assQtyTxt = textBox("assignedstockquantity", stockAssignDCEntity.assQty, stockAssignDCEntity.assQty_=, classOf[Float], item, assQtyMSCSettings, VarModel(stockAssignDCEntity.assQty, stockAssignDCEntity.assQty_=), wmc)
        wmc.add(assQtyTxt.add(
          new AjaxEventBehavior("onfocus") {
            def onEvent(target: AjaxRequestTarget) {
              /* Get the currently selected StockAssignDCEntity, as a selected dc entity */
              selectedDCEntity = item.getDefaultModel().getObject().asInstanceOf[StockAssignDCEntity]
            }
          }))

      }
      def getQtygap: Float = {
        var qtyGap = 0f
        if (RootApp.sqsBoxCap(selFilterEnty.puar.toInt).equalsIgnoreCase("1") && stockAssignDCEntity.orderFactor ==true && stockAssignDCEntity.kgPiece==1) {
          val dcMoq = stockAssignDCEntity.moq
          qtyGap = if (dcMoq != 0.0)stockAssignDCEntity.quantityGapForDisplay / dcMoq else stockAssignDCEntity.quantityGapForDisplay
        } else qtyGap = stockAssignDCEntity.quantityGapForDisplay
        qtyGap
      }
      val quantityGapForDisplay = getQtygap
      

        wmc.add(getMSFloatLabel("quantitygap", VarModel(quantityGapForDisplay) ,2, stockAssignDCEntity))
        wmc.add(new TrafficLight("taffLight", getSignalCode(stockAssignDCEntity.isQuantityGapBalanced))) 
        var remQtyMSCSettings = (MSCompSettings(() => true, () => !mainPage.pushthrough))
        wmc.add(MSAjaxLink("avlStockLnk",
          (target: AjaxRequestTarget) => {
            val dcNumber = wmc.get("dcno").getDefaultModel().getObject().asInstanceOf[Int]
            selectedDCEntity = item.getModelObject()
            launchStockDetails(target, dcNumber)
          },
          (target: AjaxRequestTarget) => {
            target.appendJavaScript("$.unblockUI();")
          }
        )(remQtyMSCSettings).add(getMSFloatLabel("availablestock", VarModel(stockAssignDCEntity.remQty), 2, stockAssignDCEntity)).setEnabled(!mainPage.pushthrough))

        wmc.add(new TrafficLight("plussign", getPlusSign(stockAssignDCEntity.canSelAddlStock)))
        wmc.add(getMSFloatLabel("ufmstock", VarModel(stockAssignDCEntity.ufmStock),2, stockAssignDCEntity))
        val nfpModal = stockAssignDCEntity.nfp match { case null | "" => VarModel(0f); case _ => VarModel(stockAssignDCEntity.nfp.toFloat)}
        wmc.add(getMSFloatLabel("nfp", nfpModal, 2, stockAssignDCEntity))
        item add wmc
      } //end of populateItem
    } //end of DataView
  dcwmc.add(stAssignDCView)
  dcwmc.add(new TableClickSelectionBehavior("#dcList"))
  dcwmc.add(new TableHighlightBehavior("#dcList"))
  
  /**
   * To get the getMSFloatLabel
   */
  def getMSFloatLabel(wid: String, model: IModel[Float], decPoints: Int, entity: StockAssignDCEntity): MSFloatLabel = {
    var msLbl = new MSFloatLabel(wid, model, decPoints) {
      override def onConfigure() = {
        super.onConfigure()
        this.add(getAttributeModifier(entity))
      }
    }

    msLbl
  } //getMSFloatLabel
  
  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: StockAssignDCEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = {
        super.onConfigure()
        this.add(getAttributeModifier(entity))
      }
    }

    msLbl
  } //getMSLabel 
  
//  /**
//   * To get the getMSFloatLabel
//   */
//  def getBigDecimalLabel(wid: String, model: IModel[BigDecimal], entity: StockAssignDCEntity): MSCurrencyLabel = {
//    var msLbl = new MSCurrencyLabel(wid, model) {
//      override def onConfigure() = {
//        super.onConfigure()
//        this.add(getAttributeModifier(entity))
//      }
//    }
//
//    msLbl
//  } //getBigDecimalLabel 

  /**
   * To get the required AttributeModifier for a given StockAssignDCEntity
   */
  def getAttributeModifier(entity: StockAssignDCEntity): AttributeModifier = {
    var result: AttributeModifier = null
    val exportedDCs = mainPage.dcExpMap.filter(_._2 == true).keys.toList
    
    exportedDCs.contains(entity.dcno) match {
      case true  => result = getGreenBoldAttModifier() //getRedBoldAttModifier()
      case false => result = getDefaultAttModifier()   // getDefaultAttModifier()
    }
    
    result
  }//end of getAttributeModifier

  /**
   * To get the traffic light signal related code.
   */
  def getSignalCode(isTrafficLight: Boolean): Byte = if (isTrafficLight) 1 else 2

  /**
   * To get the Plus Sign symbol related code.
   */
  def getPlusSign(canSelAddlStock: Boolean): Byte = if (canSelAddlStock) 3 else 5

  /**
   * To launch the store panel for a selected subsystem article number
   */
  def launchStorePanel(target: AjaxRequestTarget): Unit = {
    var subSysNo = -1
    var dcNumber = -1
    try {
      subSysNo = getArticleListPanel.selectedArticle.subSysNo
      dcNumber = selectedDCEntity.dcno
      log.debug("Chosen SubsysArtNo:" + subSysNo + " DC Number:" + dcNumber)

      /* Get the selected article */
      var selArtEnty = getArticleListPanel.selectedArticle
       var zeroMoqCheck = false 
      /* To set the header caption for stock details */
      storeArticleLblInfo = (mainPage.getKeyVal("artInfoArticle") + " " + selArtEnty.artNo + " " + mainPage.getKeyVal("artInfoVar") + " " + selArtEnty.varNo
        + " " + mainPage.getKeyVal("artInfoBundle") + " " + selArtEnty.bundleNo + " " + mainPage.getKeyVal("artInfoSubSysNo") + " " +
        (if (selArtEnty.articleDesc == null) "" else selArtEnty.articleDesc.trim) + " " +
        (if (selArtEnty.sortText == null) "" else selArtEnty.sortText.trim) + "/" +
        (if (selArtEnty.sizeText == null) "" else selArtEnty.sizeText.trim))

      /* Create required map from the List */
      val dcMap = new HashMap[Int, List[StockAssignStoreEntity]]()
      mainPage.getSelectedArticle.dcEntities.foreach(ele =>{
        mainPage.setSalesOpenStockInfo(ele.stEntities,selArtEnty)
        dcMap.put(ele.dcno, ele.stEntities.toList)})

      /* To prepare the title of each dc as follows, gives the map[dc_id, dc_title]   
  		 <DCNumber> / Order Factor: <MOQ of WH> || <multiple checkbox> / Rem.Stock:<Rem. Stock DC level> */  
      var dcTitlesMap = mainPage.getSelectedArticle.dcEntities.groupBy(_.dcno).mapValues(f => {
        if(f(0).moq==0f && selArtEnty.kgPiece==1 &&  RootApp.sqsBoxCap(mainPage.getSelFilterEntity().puar.toInt).equalsIgnoreCase("1"))
        {
          zeroMoqCheck= true
        }
        val ordFactor = if (f(0).orderFactor) "X" else " "
        (mainPage.getKeyVal("artInfoDC") + " " + f(0).dcno + " / " + mainPage.getKeyVal("saOrderFactor") +  mainPage.numFormat.format(f(0).moq) + "[" + ordFactor + "]" 
        		+ " / " + mainPage.getKeyVal("saRemStock") + mainPage.numFormat.format(UFMUtils.RoundFloat2BigDec(f(0).remQty, 1,isZeroMoq = zeroMoqCheck)))
      })
      
      /* Get the Access to the StorePanel and call the method to set the new DCData */
      val storePanel = mainPage.storeBlock.get("stockAssignStorePanel").asInstanceOf[StockAssignStorePanel]
      storePanel.storePromoList = mainPage.storePromoList
      storePanel.setDCData(dcMap, dcTitlesMap, Some(dcNumber), false)
      
      /*storePanel.setPromoData(selArtEnty.artNo, selArtEnty.varNo, selArtEnty.bundleNo,
          getSession().asInstanceOf[RootSession].dateFormat.parse(mainPage.pageParameters.get("ddsid").toString))
      storePanel.setArticlesStoresStock(selArtEnty)*/
      
      /* To show the store view */
      mainPage.showStoreView(target)

      /* To set the store save and export button status in next/previous navigation or direct launch, 
	     * based on modified/updated store status */
      mainPage.setStoreSaveBtnStatus(selArtEnty.isStoreUpdated(), target)
      if (selArtEnty.isStoreCaclRequired()) {
        mainPage.setStoreSaveBtnStatus(true, target)
        mainPage.setCalcBtnStatus(true, target)
      }
    } catch {
      case e: Exception => {
        log.error("Selected SubSystem and DC Numbers:" + subSysNo + ", " + dcNumber)
        log.error("Failed to launch the store panel:" ,e)
      } //end of case  		
    } //end of try
  } //end of launchStorePanel

  /**
   * To get the StockAssignStockDetail dialog caption, this has to be build dynamically.
   */
  def getStockDetailsParams(): List[Any] = {
    var liParams = List[Any]()
    try {
      if (selectedDCEntity != null) {
        /* Get the selected article */
        val artEnty = this.getArticleListPanel.selectedArticle
        liParams = List(getSelectedOrderDate, getSelectedOrderDate, getSelectedProjectId, getStoreDeliveryDate,
          //QC19351: removed NNBP fetching from stock details screen
          //sasdGlue.getVLHierLfd(getSelectedProjectId).get, 
          artEnty.artNo, artEnty.varNo, artEnty.bundleNo, selectedDCEntity.dcno
          , RootAppConstants.STOC_TYP, RootAppConstants.STATUS_EXP)
      } //end of null check.
    } catch { case e: Exception => log.error("Unable to get proper parameters to show related stock details:" ,e) }
    liParams
  } //end of getModelTitle 

  /**
   *  This method creates an ajax enabled input field
   */
  
 def textBox[T](markupid: String, getter: => T, setter: T => Unit, cls: java.lang.Class[T], item: Item[StockAssignDCEntity], settings: MSCompSettings,model: IModel[T],container: WebMarkupContainer): MSRichGenTextField[T] = {
   // val textField = MSRichGenTextField(markupid, VarModel(getter, setter), cls)(settings)
    val textField = MSRichGenTextField(markupid, model,container)(settings)
    val  index = item.getIndex()
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
       if (getArticleListPanel.selectedArticle != null) {   
         
          val dcEntity = item.getModelObject()
          val dcMoq = dcEntity.moq
            var isDecimal=false
          if(dcMoq% 1 != 0){
            isDecimal=true
          }
          else{
            isDecimal=false
          }
            
             if(RootApp.sqsBoxCap(selFilterEnty.puar.toInt).equalsIgnoreCase("1") && dcEntity.orderFactor ==true && dcEntity.kgPiece ==1){
            if ((dcEntity.assQtyTemp > 0)||(dcEntity.assQtyTemp > 0 && dcEntity.assQtyTemp <= dcEntity.wishQty)) {
            //box calculation for decimal moq and less than 1 orderquantity
            if(isDecimal&&(dcEntity.assQtyTemp>0&&dcEntity.assQtyTemp<=1)){
              dcEntity.assQtyTemp_=(1)
              
              val result=mainPage.getOneDicimal(1*dcMoq)
              dcEntity.assQty_=(result) 
            }
            //box calculation for decimal moq and given orderquantity in decimal and greater than 1
            if(isDecimal&&(dcEntity.assQtyTemp%1!=0)&&((dcEntity.assQtyTemp>1))){
              val roundedTempAssQty = Math.ceil(dcEntity.assQtyTemp).toFloat
              val assQty=(roundedTempAssQty*dcMoq)
              dcEntity.assQtyTemp_=(roundedTempAssQty)
              
              dcEntity.assQty_=(assQty)
            }
            else{
              val resultMoq = dcEntity.assQtyTemp.ceil
              dcEntity.assQtyTemp_=(resultMoq)
              
              val result=mainPage.getOneDicimal(resultMoq*dcMoq)
              dcEntity.assQty_=(result) 
            }
             
          }else if(dcEntity.assQtyTemp == 0)
          {
            
              dcEntity.assQtyTemp_=(0)
              dcEntity.assQty_=(0)
          }
            
          }
          val artEnty = getArticleListPanel.selectedArticle
           if(dcEntity.assQty <= dcMoq && dcEntity.assQty!=0)   dcEntity.assQty = dcMoq
          var boxArtCalCheck = if(isDecimal ==true && artEnty.boxDisplay && dcEntity.orderFactor == false && artEnty.kgPiece == 1)true else false
          var isZeroMoq = if(dcEntity.moq == 0f && RootApp.sqsBoxCap(selFilterEnty.puar.toInt).equalsIgnoreCase("1") && artEnty.kgPiece == 1) true else false
            
         
         
          doRunDCCalculation(target,boxArtCalCheck,isZeroMoq)
        if(artEnty.boxDisplay && dcEntity.orderFactor ==true && dcEntity.kgPiece==1 ) textField.setDefaultModelObject(dcEntity.assQtyTemp)
         target.add(textField)
         target.appendJavaScript("$('input[tabindex="+(index + 10000+1)+"]').select();") 
        }//end of null check.  
      }
    })
    
    /* For history data user can not change the assigned qty */
    textField.setEnabled(!mainPage.isHistoryData)
    textField.add(new AttributeModifier("tabindex", (index + 10000) + "")  )
    val js = "{$('#dcList').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js)))  
    textField
  } //end of textBox
  
  /**
   * To run the DC calculation
   */
  def doRunDCCalculation(target: AjaxRequestTarget,boxArtCalCheck:Boolean =false,isZeroMoq:Boolean=false):Unit = {
  	try {
	  	/* Run calc routine at dc level */
	    getArticleListPanel.doRunCalcRoutine(target, getArticleListPanel.selectedArticle.DC, selectedDCEntity.dcno, isBoxArtCalCheck=boxArtCalCheck ,isZeroMoq=isZeroMoq)
	    /* To view the updated values */
	    target.add(mainPage.stockAssignArtList.mainwmc)
	    /* To refresh the calculated/updated DC values if the calculation is done from DC text field */
	    getArticleListPanel.populateChildRecords(target, getArticleListPanel.selectedArticle)          
	    /* To set the button status if any */
	    mainPage.setArtDcSaveBtnStatus(true, target)
    } catch { case e: Exception => log.error("Unable to get do DC calculation:" ,e) }
  }

  /* Create a modal window component and add it to the Panel */
  var sadModal = new ModalWindow("stockAssignDetailsmodalWindow")
  sadModal.setTitle(mainPage.getKeyVal("stockDetailsTile"))
  this add (sadModal)

  sadModal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {
      target.add(getArticleListPanel.mainwmc)
//		WARNING - do not add the following - it is done in populateChild
//      target.add(StockAssignDCPanel.this.dcwmc)
      target.appendJavaScript("var txtfield=$('input.[tabIndex=" + getArticleListPanel.currArtOnPaginatorIndex + "]');$(txtfield).click();")
    }
  })

  /**
   * To show Stock details panel
   */
  def launchStockDetails(target: AjaxRequestTarget, dcno: Int) {
    try {
      /* To remove the existing feedback msg if any */
      mainPage.removeMsg(target)

      val modalpanel = new StockAssignStockDetails(sadModal, sadModal.getContentId, this)
      sadModal.setContent(modalpanel)
      sadModal.setInitialWidth(1200)
      sadModal.setInitialHeight(510)

      target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
      sadModal.show(target)
    } catch {
      case e: Throwable => log.error("StockDetails Launch Is Failed:" ,e)
    }
  } //end of launchStockDetails

  /** To get the stockAssignArtPanel object */
  def getArticleListPanel: StockAssignmentArtList = mainPage.artDcBlock.get("stockAssignArtPanel").asInstanceOf[StockAssignmentArtList]

  /** To get the StockAssignmentScreen object */
  def getMainPage: StockAssignmentScreen = mainPage

  /**
   * To get the StockAssignStockDetail dialog caption, this has to be build dynamically.
   */
  def getModelTitle(): String = {
    var sdTitle = ""
    try {
      if (selectedDCEntity != null) {
        val selDCNo = selectedDCEntity.dcno
        /* Get the selected article */
        val articleEntity = this.getArticleListPanel.selectedArticle
        val artDesc = if (articleEntity.articleDesc == null) "" else articleEntity.articleDesc.trim()
        val sortTxt = if (articleEntity.sortText == null) "" else articleEntity.sortText.trim()
        val sizeTxt = if (articleEntity.sizeText == null) "" else articleEntity.sizeText.trim()

        if (articleEntity != null)
          sdTitle = (mainPage.getKeyVal("artInfoDC") + " " + selDCNo + " " + mainPage.getKeyVal("artInfoArticle") + " " + articleEntity.artNo +
            " " +  mainPage.getKeyVal("artInfoVar") + " " + articleEntity.varNo + " " + mainPage.getKeyVal("artInfoBundle") + " "
            + articleEntity.bundleNo + "/ " + artDesc + " / " + sortTxt + sizeTxt)
      } //end of null check.
    } catch { case e: Exception => log.error("" ,e) }
    sdTitle
  } //end of getModelTitle 

  /**
   * Run the calculation routine, and update the values accordingly.
   */
  def doRunCalcRoutine(target: AjaxRequestTarget): Unit = {
    //Call the calculation routine here and to the respective operations.
    log.debug("Calc routine begin")
  } //end of doRunCalcRoutine 

  /**
   * To enable/disable the save button, in button panel
   */
  def setSaveButtonStatus(isEnable: Boolean, target: AjaxRequestTarget) {
    mainPage.setArtDcSaveBtnStatus(isEnable, target)
  }

  /**
   * To get the selected order date, which will be used in stock details to show + symbol for rem.stock.
   */
  def getSelectedOrderDate(): java.util.Date = selFilterEnty.orderDay

  /**
   * To get the selected delivery date, which will be used in stock details to show + symbol for rem.stock.
   */
  def getDCDeliveryDate(): java.sql.Date = DateUtil.toSqlDate(selFilterEnty.delDayDc.get)
  
  
  /* To get the store delivery date */
  def getStoreDeliveryDate(): java.sql.Date = DateUtil.toSqlDate(selFilterEnty.deliveryDaySID)

  /**
   * To get the selected project id.
   */
  def getSelectedProjectId(): Int = selFilterEnty.projektID

  /**
   * To get the selected delivery date, which will be used in stock details to show + symbol for rem.stock.
   */
  def isHistoryData(): Boolean = mainPage.isHistoryData
}//end of class