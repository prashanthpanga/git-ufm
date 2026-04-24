package net.metrosystems.ufm.supplierassignment.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ HashMap, ListBuffer, ListMap }
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import org.apache.wicket.ajax.{ AjaxEventBehavior, AjaxRequestTarget }
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.{ CheckBox, Form }
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.{ RootApp, RootAppConstants }
import net.metrosystems.base.web.behavior.{TableClickSelectionBehavior, TableHighlightBehavior }
import net.metrosystems.base.web.component.label.{ MSCurrencyLabel, MSLabel }
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.util.UFMUtils
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.model.IModel
import net.metrosystems.base.util.StateChangeType
import org.apache.wicket.AttributeModifier
import net.metrosystems.ufm.common.util.UFMUtils.{ getDefaultAttModifier, getGreenBoldAttModifier }
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.ufm.supplierassignment.entity.SADCEntity
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.ufm.supplierassignment.entity.SASupplierEntity
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.ufm.supplierassignment.entity.SAStoreEntity
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.ufm.supplierassignment.entity.SAOrderEntity
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.markup.repeater.RepeatingView
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.ufm.supplierassignment.entity.SAAddStOrdRsltEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDRoundParamEntity
import net.metrosystems.ufm.supplierassignment.entity.SAOrderEntity
import net.metrosystems.ufm.supplierassignment.entity.SAOrderEntity
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallWithKeysListener
import net.metrosystems.base.web.component.textfield.MSRichDateTextField

/* Companion class */
class SADCPanel(id: String, var dcmasterList: ListBuffer[SADCEntity], var mainPage: SAScreen) extends Panel(id) {

  val pageRef = this

  val selFilterEnty = mainPage.getSelFilterEntity()
  val isSunConForLeadTimeCorr = RootApp.isSunLeadTimeCorr
  val session = getSession().asInstanceOf[RootSession]
  
  val bbxdLeadTime = RootApp.bbxdLeadTime
  val _dcmasterList = ListBuffer[SADCEntity]()
  _dcmasterList.appendAll(dcmasterList.sortWith((a, b) => (a.dcNo < b.dcNo)))

  var errorList:ListBuffer[String]=new ListBuffer[String]()
  /** Sort the master list articles in ascending order */
  def sortingEntities() = {
    _dcmasterList.clear
    dcmasterList.foreach(dc => {
      val sortedSupList = dc.supplierList.sortBy(_.supplierNo)
      dc.supplierList.clear
      sortedSupList.foreach(enty => dc.supplierList.+=(enty))
    })
    _dcmasterList.++=:(dcmasterList.sortWith((a, b) => (a.dcNo < b.dcNo)))
  } //end of sortingEntities
  
  def mappingPaletFactor()={
   _dcmasterList.foreach{
    ele=> {
      ele.supplierList.foreach{sup=>
        if(sup.palFactor!=null && !sup.palFactor.equals("") && sup.palFactor!=null && !sup.palFactor.equals("0")){
       val tup= UFMUtils.getPrePalNPosPalFactor(if(sup.palFactor!=null && !sup.palFactor.equals(""))sup.palFactor.toInt else 0,sup.orderQuantity)//    
        sup.prevPal=tup._1.toString
        sup.nextPal=tup._2.toString
      }
      }
    }
  }
  }
  /**calling the sorting*/
  sortingEntities
  mappingPaletFactor
  /* To capture the selected entity, in DC table, initial is head entity*/
  var selectedDCEntity: SADCEntity = if (dcmasterList != null && dcmasterList.size > 0) dcmasterList.head else null
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1

  var currTabIndex = 0

  /* This will be used in store details panel */
  var storeArticleLblInfo = ""

  
  /* Create the form */
  val saDCForm = new Form("saDCForm")
  this add (saDCForm)

  val dcwmc = new WebMarkupContainer("dcwmc")
  dcwmc.setOutputMarkupId(true)
  saDCForm.add(dcwmc)

  /* Create Header List
  * The Header is created by adding AJAX Links to a WebMarkupContainer
  * Additionally we add the IDs of the Links to a ListMap
  * This ListMap is later used during the population of the data to decide if the column shall be visible or not
  * If the Header column is visible then the data column shall also be visible
  * and the other way round */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  dcwmc add createIndicatingAjaxLink("dcnoLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("dcLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("dcdeldateLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("dcMoqLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("supplierMoqLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("storequantityLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("orderNoLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("stockorderNoLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("suppNoLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("orderQuantityLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("quantitygapLnk", linkMap)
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
        /* Sorting shall be done for any of the other columns 
           First clear the current list */
        var supSortAlg = (a1: SAOrderEntity, a2: SAOrderEntity) => true
        if (this.getId().equals("suppNoLnk")) {
          supSortAlg = this.getId() match {
            case ("suppNoLnk") if ascendingSort => (a1: SAOrderEntity, a2: SAOrderEntity) => if (a1.supplierNo < a2.supplierNo) true else false
            case ("suppNoLnk") => (a1: SAOrderEntity, a2: SAOrderEntity) => if (a1.supplierNo > a2.supplierNo) true else false
            case _ => (a1: SAOrderEntity, a2: SAOrderEntity) => true
          } //end of match

          _dcmasterList.appendAll({
            dcmasterList.foreach(art => {
              val sortedSupList = art.supplierList.sortWith(supSortAlg)
              art.supplierList.clear
              sortedSupList.foreach(enty => art.supplierList.+=(enty))
            })
            dcmasterList
          })
        } else {
          /* Define the algoritham for sorting*/
          var sortingAlg = this.getId() match {
            case ("dcnoLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.dcNo < a2.dcNo) true else false
            case ("dcnoLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.dcNo > a2.dcNo) true else false
            case ("dcLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.dcName < a2.dcName) true else false
            case ("dcLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.dcName > a2.dcName) true else false
            case ("dcdeldateLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.dcDelDate.toString() < a2.dcDelDate.toString()) true else false
            case ("dcdeldateLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.dcDelDate.toString() > a2.dcDelDate.toString()) true else false
            case ("dcMoqLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.dcMoq < a2.dcMoq) true else false
            case ("dcMoqLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.dcMoq > a2.dcMoq) true else false
            case ("supplierMoqLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.supplierMoq < a2.supplierMoq) true else false
            case ("supplierMoqLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.supplierMoq > a2.supplierMoq) true else false
            case ("storequantityLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.wishQuantity < a2.wishQuantity) true else false
            case ("storequantityLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.wishQuantity > a2.wishQuantity) true else false
            case ("orderNoLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.orderNo < a2.orderNo) true else false
            case ("orderNoLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.orderNo > a2.orderNo) true else false
            case ("stockorderNoLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.stockOrderNo < a2.stockOrderNo) true else false
            case ("stockorderNoLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.stockOrderNo > a2.stockOrderNo) true else false
            /*case ("suppNoLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.supplierNo < a2.supplierNo) true else false
          case ("suppNoLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.supplierNo > a2.supplierNo) true else false*/
            case ("orderQuantityLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.orderQuantity < a2.orderQuantity) true else false
            case ("orderQuantityLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.orderQuantity > a2.orderQuantity) true else false
            case ("quantitygapLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.quantityGap < a2.quantityGap) true else false
            case ("quantitygapLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.quantityGap > a2.quantityGap) true else false
            case ("sperrStatusLnk") if ascendingSort => (a1: SADCEntity, a2: SADCEntity) => if (a1.sperrStatus < a2.sperrStatus) true else false
            case ("sperrStatusLnk") => (a1: SADCEntity, a2: SADCEntity) => if (a1.sperrStatus > a2.sperrStatus) true else false
            case _ => (a1: SADCEntity, a2: SADCEntity) => true
          } //end of match

          _dcmasterList.appendAll(dcmasterList.sortWith(sortingAlg))
        }
        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort

        /* Now add or replace the dataview, and by doing this the newly created sorted list will be taken. */

        // dcwmc.addOrReplace(stAssignDCView.getParent)

        /* tell the AJAX request target to render the container anew */
        target.add(dcwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /** Create the data view for DC Entities */
  var ldv = new ListDataProvider[SADCEntity](_dcmasterList)

  var cssClass = false

  val dcPanelStartIndex = 10000
  var txtFieldIndex = dcPanelStartIndex + _dcmasterList.size + 1

  val suppAssignDCView = new DataView[SADCEntity]("dcList", ldv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(item: Item[SADCEntity]) {
      /* This WebMarkupContainer will hold a master record and all of the detail records
	       * this is necessary if one needs to do something which shall effect a master record
	       * and all its detail records e.g. even/odd colorscheme  */
      val dcWmc = new RowWMC("dcwmc", item)
      dcWmc.setOutputMarkupId(true)
      item add dcWmc

      /* To capture the selected row/object in the dc block */
      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          /* Get the currently selected SADCEntity, as a selected dc entity */
          setSelectionData(item)
        }
      })

      /* Get the model object */
      val dcEnty = item.getModelObject()
      if(mainPage.selFLEnty.dcDeldateMap.contains(dcEnty.dcNo)) dcEnty.dcDelDate=DateUtil.df.parse(mainPage.selFLEnty.dcDeldateMap.get(dcEnty.dcNo).get)

      /* Creating columns for the master record in the dc table.
	       * dummy columns are necessary, as some columns will have no values in the master record,
	       * but it is needed to be able to hide and show the columns */

      dcWmc.add(getMSLabel("dcno", VarModel(dcEnty.dcNo), dcEnty))
      dcWmc.add(getMSLabel("dc", VarModel(dcEnty.dcName), dcEnty))
      val dcDelDate = new MSRichDateTextField("deliveryDayDC", VarModel(dcEnty.dcDelDate, dcEnty.dcDelDate_=))
      dcDelDate.setOutputMarkupId(true)
      dcWmc.add(dcDelDate)
      
      
      dcDelDate.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      
      if(DateUtil.isPastDate(dcEnty.dcDelDate))
        {
        dcEnty.isDcDelDayPastDate=true
        mainPage.selFLEnty.deliveryDayDC=dcEnty.dcDelDate
        mainPage.showErrorMsg(mainPage.getKeyVal("DelDatShouldLessthanOrdDate"), target)
        errorList.+=(mainPage.getKeyVal("DelDatShouldLessthanOrdDate"))
        mainPage.buttonPanel.enableArtDcSaveStatus_=(false); target add mainPage.buttonPanel.artWmc
        } else if(dcEnty.dcDelDate.after(DateUtil.getDate(mainPage.selFLEnty.deliveryDaySID))){
           dcEnty.isDcDelDayPastDate=true
          errorList.+=(mainPage.getKeyVal("DelDatShouldLessthanSidDelDate"))
           mainPage.showErrorMsg(mainPage.getKeyVal("DelDatShouldLessthanSidDelDate"), target)
        mainPage.buttonPanel.enableArtDcSaveStatus_=(false); target add mainPage.buttonPanel.artWmc
        }else
          {
        if(mainPage.selFLEnty.dcDeldateMap.contains(dcEnty.dcNo)) mainPage.selFLEnty.dcDeldateMap.update(dcEnty.dcNo,DateUtil.df.format(dcEnty.dcDelDate) )
        //  mainPage.dcListForDelDateUpdate.get(dcEnty.dcNo).head.get(0).dcDelDate=dcEnty.dcDelDate
          println(mainPage.selFLEnty.dcDeldateMap.get(dcEnty.dcNo).get+"------------"+dcEnty.dcNo)
         if(dcEnty.isDcDelDayPastDate) dcEnty.isDcDelDayPastDate=false
          if(_dcmasterList.filter( ele => ele.isDcDelDayPastDate.==(true)).size==0)
            {
            errorList.clear()
            mainPage.removeMsg(target)
            }
          
          
         if( mainPage.mdArtDcSaLb.filter { ele => ele._orderQuantity>0  &&(ele.getChangeType()== StateChangeType.UPDATE||ele.getChangeType()== StateChangeType.ADD)}.size>0 && _dcmasterList.filter( ele => ele.isDcDelDayPastDate.==(true)).size==0)  
           mainPage.buttonPanel.enableArtDcSaveStatus_=(true);
         target add mainPage.buttonPanel.artWmc
        //  mainPage.selFLEnty.deliveryDayDC=dcEnty.dcDelDate
          }
      
      val result=mainPage.getSACUDGlue.checkvalidDelDateForDC(dcEnty.dcNo,selFilterEnty.orderDay, dcEnty.dcDelDate)
      // val result=mainPage.getSACUDGlue.calLeadtimeCorrDelDateForDC(dcEnty.dcNo,selFilterEnty.orderDay,dcEnty.dcDelDate)
      
     //  if(mainPage.selFLEnty.dcDeldateMap.contains(dcEnty.dcNo)) mainPage.selFLEnty.dcDeldateMap.update(dcEnty.dcNo,DateUtil.df.format(result) )
      val param=HashMap("nextvaliddate"->result._2.toString())
      if(result._1.equals("false")) mainPage.showInfoMsg(mainPage.getKeyValue("NotValidDate", param), target)
      
    }
  })
      dcWmc.add(new MSLabel("sperrStatus", VarModel(if(dcEnty.sperrStatus == 2) "2" else "")).setVisible(linkMap.get("sperrStatusLnk").get.isVisible))
      dcWmc.add(getMSLabel("dcMoq", VarModel(dcEnty.dcMoq), dcEnty))
      dcWmc.add(new CheckBox("dcMoqchk", VarModel(dcEnty.dcOrderFactor, dcEnty.dcOrderFactor_=)))

      dcWmc.add(MSAjaxLink("callDCPanelLnk",
        (target: AjaxRequestTarget) => {
          /*  Now show StoreScreen Panel and afterwards hide the article and DC block
	    		     by retrieve data for the store panel for the selected article*/
          if (getArtileListPanel.selectedArticle != null) {
            mainPage.removeMsg(target)
            setSelectionData(item)
            launchStorePanel(target)
          } else {
            log.debug("Select the article from the list of available onces, before launching the store details view")
          } //end of article selection check.
        },
        (target: AjaxRequestTarget) => {
          target.appendJavaScript("$.unblockUI();")
        }
      ).add(getFloatLabel("storeQuantity", VarModel(dcEnty.wishQuantity), dcEnty)))

      dcWmc.add(getFloatLabel("quantityGap", VarModel(dcEnty.quantityGapForDisplay()), dcEnty))
      //verify if quantity gap is balanced for  children stores as well
      dcWmc.add(MSAjaxLink("img_green_circle", (target: AjaxRequestTarget) => (), (target: AjaxRequestTarget) => ())(MSCompSettings(() => (dcEnty.isQuantityGapBalanced), () => true)))
      dcWmc.add(MSAjaxLink("img_red_circle", (target: AjaxRequestTarget) => (), (target: AjaxRequestTarget) => ())(MSCompSettings(() => (!dcEnty.isQuantityGapBalanced), () => true)))

      /*launch the Add Supplier dialog*/
      val doAddSupFunc = (target: AjaxRequestTarget) => {
        log.debug("Do show Add Supplier view")
        setSelectionData(item)
        mainPage.level_=("DCLevel")
        val supSrchPanel = new SASuppSrchPanel(mainPage.modal.getContentId(), mainPage.modal, mainPage)
        supSrchPanel.doSupSrchExecute(target)
        mainPage.modal.setInitialWidth(610)
        mainPage.modal.setInitialHeight(250)
        mainPage.modal.setContent(supSrchPanel)
        //target.appendJavaScript("Wicket.Window.get().center();")
        mainPage.openModal(supSrchPanel, target)
      }

      /*val nwStockList = ListBuffer[SAAddStOrdRsltEntity]()
      if (mainPage.saArtList.selectedArticle != null && dcEnty != null) {
        nwStockList.++=(setStockAdlValues(mainPage.saArtList.selectedArticle.proArtId, dcEnty))
      }*/

      /*launch the Add Stock dialog*/
      val doAddStockFunc = (target: AjaxRequestTarget) => {
        log.debug("Do show Add Stock Order view")
        setSelectionData(item)
        launchStockOrderPanel(target, dcEnty, mainPage.saArtList.selectedArticle.proArtId)
      }
      val addSupDisable = MSAjaxLink("addSupDisable", doDisableFunc, doErrorFunc, dcWmc)(MSCompSettings(() => mainPage.isHistoryData, () => false))
      val addSup = MSAjaxLink("addSup", doAddSupFunc, doErrorFunc, dcWmc)(MSCompSettings(() => !mainPage.isHistoryData, () => !mainPage.isHistoryData))

      val isAddStockEnable = !mainPage.isHistoryData && dcEnty.nwStockList.size > 0

      val addStockDisable = MSAjaxLink("addStockDisable", doDisableFunc, doErrorFunc, dcWmc)(MSCompSettings(() => !isAddStockEnable, () => false))
      val addStock = MSAjaxLink("addStock", doAddStockFunc, doErrorFunc, dcWmc)(MSCompSettings(() => isAddStockEnable, () => isAddStockEnable))

      //to generate alternate even odd rows whether it is dc row or supplier row or stock order row
      dcWmc.add(new AttributeModifier("class", getCssClass(item.getIndex())))

      dcWmc.add(new AttributeModifier("tabindex", (dcPanelStartIndex + _dcmasterList.indexOf(dcEnty) + 1) + ""))

      val supRV = new RepeatingView("supplierList")
      dcEnty.supplierList.foreach(supEle => generateSupRows(supEle, item, supRV, dcWmc))
      item add (supRV)

      val stOrdRV = new RepeatingView("stockList")
        //UFM-531 supplier Exchange for OMSO for new generated stock orders
      dcEnty.stockList.filter(_.orderQuantity>0).foreach(stOrdEle => generateStOrdRows(stOrdEle, item, stOrdRV, dcWmc))
      item add (stOrdRV)

      item add dcWmc
    } //end of populateItem
  } //end of DataView
  dcwmc.add(suppAssignDCView)
  dcwmc.add(new TableClickSelectionBehavior("#dcList"))
  dcwmc.add(new TableHighlightBehavior("#dcList"))
     
  def generateSupRows(supEnty: SAOrderEntity, item: Item[SADCEntity], supRV: RepeatingView, parentRowWmc: RowWMC[_]) = {
    val supplierList = new RowWMC(supRV.newChildId(), item)
    supplierList.setOutputMarkupId(true)

    //to generate alternate even odd rows whether it is dc row or supplier row or stock order row
    supplierList.add(new AttributeModifier("class", getCssClass()))
    supRV.add(supplierList)

    val supWmc = MSWebMarkupContainer("supWmc")
       
    val palfactor =new MSLabel("palFacNr1", VarModel(supEnty.palFactor))
    palfactor.setOutputMarkupId(true)
    palfactor.setOutputMarkupPlaceholderTag(true)

    supWmc.add(palfactor)
    val prevPal=new MSLabel("prePalNr1", VarModel(supEnty.prevPal))
    prevPal.setOutputMarkupId(true)
    prevPal.setOutputMarkupPlaceholderTag(true)

    supWmc.add(prevPal)
    val nextPal=new MSLabel("nextPalNr1", VarModel(supEnty.nextPal))
        nextPal.setOutputMarkupId(true)
    nextPal.setOutputMarkupPlaceholderTag(true)
    supWmc.add(nextPal)
    supWmc.add(new MSLabel("supplierMoq", VarModel(supEnty.supplierMoq)))
    supWmc.add(new CheckBox("supplierMoqChk", VarModel(supEnty.supplierOrderFactor, supEnty.supplierOrderFactor_=)))
    supWmc.add(new MSLabel("orderNo", VarModel(if (supEnty.isPAxdSupp || selFilterEnty.assortType == RootAppConstants.BBXDDSD) "div." else supEnty.orderNo)))

    val supNoWmc = MSWebMarkupContainer("supNoWmc", supEnty.supplierName)
    supNoWmc.setOutputMarkupId(true)
    supNoWmc.setOutputMarkupPlaceholderTag(true)

    supNoWmc.add(MSRichGenTextField("supplierNo", VarModel(supEnty.supplierNo)))
    supWmc add supNoWmc

    val isEditable = (!mainPage.isHistoryData && !(supEnty.ordStatus.equals(RootAppConstants.STATUS_ORDERED) || supEnty.ordStatus.equals(RootAppConstants.STATUS_EXP)))
    var qtyMSCSettings = MSCompSettings(() => true, () => isEditable)
    val suppText = textBox("dcOrderQuantityTxt", VarModel(supEnty.orderQuantity, supEnty.orderQuantity_=), 2, qtyMSCSettings, supEnty, item, parentRowWmc,supNoWmc)
    suppText.isOldValReq_=(true)
    supWmc.add(suppText)
    /*supWmc.add(new MSLabel("quantityGap", VarModel(supEnty.qtyGap)))
    supWmc.add(new TrafficLight("taffLight", mainPage.getSignalCode(supEnty.qtyGap >= 0f)))*/

    val doDelSupFunc = (target: AjaxRequestTarget) => {
      try {
        log.info("Delete Supplier called at DC Level for supplier "+supEnty.supplierNo +" for article "+ mainPage.saArtList.selectedArticle.artNr )
        if (mainPage.saArtList._masterList.filter(ele => ele.getChangeType == StateChangeType.UPDATE || ele.getPriceChangeType == StateChangeType.UPDATE).size > 0) {
          log.info("SA Article save called before Supplier Delete Call")
          mainPage.getSACUDGlue.doSync4ArtLevel(mainPage.saArtList._masterList)
        }
        mainPage.getSACUDGlue.doDeleteSuplr(supEnty.tid_lief, supEnty.supplierNo, mainPage.saArtList.selectedArticle.proArtId, null, item.getModelObject())
        mainPage.operations.doArtDCRefresh(target)
        mainPage.saArtList.setArticleSelection(target)
      } catch {
        case e: Exception => {
          log.error("Selected Supplier Record:" + supEnty.supplierNo)
          log.error("Deletion of suppliers records is failed for a selected parent record (Article)" ,e)
        }
      }
    }
    val delSupDisable = MSAjaxLink("delSupDisable", doDisableFunc, doErrorFunc, supWmc)(MSCompSettings(() => !isEditable, () => false))
    val delSup = MSAjaxLink("delSup", doDelSupFunc, doErrorFunc, supWmc)(MSCompSettings(() => isEditable, () => isEditable))
    supplierList.add(supWmc)
  }

  def generateStOrdRows(stOrdEnty: SAOrderEntity, item: Item[SADCEntity], stOrdRV: RepeatingView, parentRowWmc: RowWMC[_]) = {
    val stOrdList = new RowWMC(stOrdRV.newChildId(), item)
    stOrdList.setOutputMarkupId(true)

    //to generate alternate even odd rows whether it is dc row or supplier row or stock order row
    stOrdList.add(new AttributeModifier("class", getCssClass()))
    stOrdRV.add(stOrdList)

    val stockWmc = MSWebMarkupContainer("stockWmc")
    
    val palfactor =new MSLabel("palFacNr", VarModel(1)).setVisible(true)
palfactor.setOutputMarkupId(true)
    palfactor.setOutputMarkupPlaceholderTag(true)

    stockWmc.add(palfactor)
    val prevPal=new MSLabel("prePalNr", VarModel(1)).setVisible(true)
    prevPal.setOutputMarkupId(true)
    prevPal.setOutputMarkupPlaceholderTag(true)

    stockWmc.add(prevPal)
      val nextPal=new MSLabel("nextPalNr", VarModel(1)).setVisible(true)
        nextPal.setOutputMarkupId(true)
    nextPal.setOutputMarkupPlaceholderTag(true)
    stockWmc.add(nextPal)
    
    stockWmc.add(new MSLabel("stockorderNo", VarModel(stOrdEnty.orderNo)))
    var qtyMSCSettings = MSCompSettings(() => true, () => (!mainPage.isHistoryData && stOrdEnty.ordArtStatus != RootAppConstants.STATUS_CLO) )
    var stockTxt = textBox("dcOrderQuantityTxt", VarModel(stOrdEnty.orderQuantity, stOrdEnty.orderQuantity_=), 2, qtyMSCSettings, stOrdEnty, item, parentRowWmc,stockWmc)
    stockTxt.isOldValReq_=(true)
    stockWmc.add(stockTxt)
    stockWmc.add(new MSLabel("goodsRecved", VarModel(if (!stOrdEnty.goodsReceivedQuantity.equals(Float.NaN)) stOrdEnty.goodsReceivedQuantity else "")))
    // val remQuantity = if (stOrdEnty.changeType == StateChangeType.ADD) stOrdEnty.tempRemainingQuantity else stOrdEnty.remainingQuantity
    val remQuantityLabel = new MSLabel("remainingQuantity", VarModel(if (stOrdEnty.tempRemainingQuantity != 0f) stOrdEnty.tempRemainingQuantity else ""))
    stockWmc.add(remQuantityLabel)
    /*stockWmc.add(new MSLabel("quantityGap", VarModel(stOrdEnty.qtyGap)))
    stockWmc.add(new TrafficLight("taffLight", mainPage.getSignalCode(stOrdEnty.qtyGap >= 0f)))*/
    val doDelStockFunc = (target: AjaxRequestTarget) => {
      log.debug("Do Delete Stock Triggered")
      if (mainPage.saArtList._masterList.filter(ele => ele.getChangeType == StateChangeType.UPDATE || ele.getPriceChangeType == StateChangeType.UPDATE).size > 0) {
        log.info("SA Article save called before stock Delete Call")
        mainPage.getSACUDGlue.doSync4ArtLevel(mainPage.saArtList._masterList)
      }
      mainPage.getSACUDGlue.delStockOrd(stOrdEnty, item.getModelObject(), mainPage.saArtList.selectedArticle.proArtId)
      mainPage.operations.doArtDCRefresh(target)
      mainPage.saArtList.setArticleSelection(target)
      // delStockOrd
    }
    val isStockDelEnable = (!mainPage.isHistoryData && stOrdEnty.changeType != StateChangeType.ADD)
    val delStockDisable = MSAjaxLink("delStockDisable", doDisableFunc, doErrorFunc, stockWmc)(MSCompSettings(() => !isStockDelEnable, () => false))
    val delStock = MSAjaxLink("delStock", doDelStockFunc, doErrorFunc, stockWmc)(MSCompSettings(() => isStockDelEnable, () => !mainPage.isHistoryData))
    stOrdList.add(stockWmc)
  }

  def getCssClass(index: Int = -1): String = {
    if (index == 0) cssClass_=(false)
    val reqCssClass = (cssClass match {
      case true => "even"
      case false => "odd"
    }).concat((index == 0) match {
      case true => " selected"
      case false => ""
    })
    cssClass_=(!cssClass)
    reqCssClass
  }

  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  /**
   *  This method creates an ajax enabled input field
   */
  def textBox(markupid: String, model: IModel[Float], scale: Int, settings: MSCompSettings,
    enty: SAOrderEntity, item: Item[_ <: Object], parentRowWmc: RowWMC[_], stockWmc: MSWebMarkupContainer): MSRichFloatTextField = {
    val textField = MSRichFloatTextField(markupid, model, scale)(settings)

    //markupid match {
    //  case "dcOrdQuantityTxt" => textField.add(new SimpleAttributeModifier("tabindex", (item.getIndex() + 1) + ""))
    //  case _ => /* only above two cases.*/
    //}

    markupid match {
      case "dcOrderQuantityTxt" => {
        enty.tabIndexValue = txtFieldIndex
        textField.add(new AttributeModifier("tabindex", txtFieldIndex + "")); txtFieldIndex += 1
      }
      case _ => /* only above two cases.*/
    }

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        mainPage.removeMsg(target)
        val dcEnty = item.getModelObject().asInstanceOf[SADCEntity]
        var msg = HashMap[String, String]()
        var stkMaxAllowedQuantity = 0f
        if (enty.supplierMoq == 0) stkMaxAllowedQuantity = getMaxStkAllowedQuantity(enty, dcEnty)
        markupid match {
          case "dcOrderQuantityTxt" => {
            val noDistStores = dcEnty.stores.filter(!_.fixed).size
            val oldValue = textField.oldVal.getOrElse(0).toString.toFloat
            if (noDistStores > 0) {
              if (enty.orderQuantity > 0) {
                val roundVal = setSupOrdQuantity(dcEnty, enty)
                if (enty.supplierMoq == 0 && stkMaxAllowedQuantity < roundVal) enty.orderQuantity_=(stkMaxAllowedQuantity) else enty.orderQuantity_=(roundVal)
              }
              if (oldValue != enty.orderQuantity) {
                getArtileListPanel.doRunCalcRoutine(target, RootAppConstants.DC, enty, parentRowWmc, dcEnty.dcNo)
                target.appendJavaScript("$('#dcList > tbody > tr').removeClass('selected');")
                target.appendJavaScript("$('#dcList > tbody:nth-of-type(" + currArtOnPaginatorIndex + ") ').find('tr:first').addClass('selected');")
              }
              if (enty.supplierMoq == 0) {
                msg = mainPage.operations.checkAnyNagStkordExst(getArtileListPanel.selectedArticle)
                enty.tempRemainingQuantity_=(enty.remainingQuantity - (enty.orderQuantity - enty.dbStockQuantity))
                mainPage.saDCPanel.txtFieldIndex = mainPage.saDCPanel.dcPanelStartIndex + mainPage.saDCPanel._dcmasterList.size + 1
                target add (dcwmc)
                target.appendJavaScript("$('#dcList > tbody > tr .findParents[tabindex=" + (currTabIndex + 1) + "]').select();")
              }
            } else {
              enty.orderQuantity_=(textField.oldVal.getOrElse(0).toString.toFloat)
              mainPage.showInfoMsg(mainPage.getKeyVal("distIsNotAllowed"), target)
            }
           if( enty.palFactor!=null && !enty.palFactor.equals("") && !enty.palFactor.equals("0")){
             val tup=UFMUtils.getPrePalNPosPalFactor(if(enty.palFactor!=null && !enty.palFactor.equals(""))enty.palFactor.toInt else 0, enty.orderQuantity)
            enty.prevPal=tup._1.toString
            enty.nextPal=tup._2.toString
           }
          }
        }
       mainPage.saArtList.mappingPaletFactor()
        target.add(dcwmc)
        target.add(stockWmc)
        target.add(textField)
         target.add(mainPage.saArtList.mainwmc)
        if (msg.isEmpty && errorList.isEmpty) {
          mainPage.buttonPanel.enableArtDcSaveStatus_=(true); mainPage.buttonPanel.enableStoreSaveStatus_=(true)
          if (enty.supplierMoq != 0) { mainPage.buttonPanel.enableNotifySuppStatus_=(true); mainPage.buttonPanel.enableSendOrdStatus_=(true) }
          target add mainPage.buttonPanel.stWmc; target add mainPage.buttonPanel.artWmc
          val iskey = getArtileListPanel._masterList.filter { x => x.dcList.filter { x => x.quantityGap>0 }.size>0 }.size>0
              mainPage.buttonPanel.setArtDcKeyDist(iskey, target)
        } else {
          mainPage.showErrorMsg(mainPage.getKeyValue("nagStkOrd", msg), target)
          mainPage.buttonPanel.enableArtDcSaveStatus_=(false); target add mainPage.buttonPanel.artWmc
        }

      } //end of onUpdate
      override def updateAjaxAttributes(attributes: AjaxRequestAttributes) {

        super.updateAjaxAttributes(attributes);

        attributes.getAjaxCallListeners().add(BlockingAjaxCallWithKeysListener());
      }
    })

    textField.add(new AjaxFormComponentUpdatingBehavior("onfocus") {
      def onUpdate(target: AjaxRequestTarget) {
        target.appendJavaScript("$('tr.[tabIndex=" + (dcPanelStartIndex + (_dcmasterList.indexOf(item.getModelObject())) + 1) + "]').click();")
        target.appendJavaScript("$(this).select();")
        log.debug("onFocus event caught")
        currTabIndex = enty.tabIndexValue
      } //end of onUpdate
    })

    textField
  } //end of textField

  def getMaxStkAllowedQuantity(enty: SAOrderEntity, dcEnty: SADCEntity) = {
    var stkMaxAllowedQuantity = 0f
    val stkActQuantity = enty.dbStockQuantity + enty.remainingQuantity
    if (dcEnty.dcOrderFactor) {
      val res = stkActQuantity / dcEnty.dcMoq
      if (res >= res.intValue()) stkMaxAllowedQuantity = res.intValue() * dcEnty.dcMoq else stkMaxAllowedQuantity = 0f
    } else {
      if (stkActQuantity >= dcEnty.dcMoq) stkMaxAllowedQuantity = stkActQuantity else stkMaxAllowedQuantity = 0f
    }
    stkMaxAllowedQuantity
  }

  def setSupOrdQuantity(dcEnty: SADCEntity, enty: SAOrderEntity) = {
    log.info("Order Quantity Entered before Moq Roundup is " + enty.orderQuantity)
    log.info("Supplier MOQ: " + enty.supplierMoq + " Suppplier Order factor is :" + enty.supplierOrderFactor + " \n ,  DC MOQ: " + dcEnty.dcMoq + "and Order factor is :" + dcEnty.dcOrderFactor)
    val roundVal = UFMUtils.getRounded2DCSuppMOQ(OMXDRoundParamEntity(enty.orderQuantity, dcEnty.dcMoq, dcEnty.dcOrderFactor, enty.supplierMoq, enty.supplierOrderFactor))
    log.info("Order Quantity after Moq Roundup is " + roundVal)
    roundVal
  }

  /**
   * To get the SupplierAddStOrdPanel dialog caption, this has to be build dynamically.
   */
  def getModelTitle(): String = {
    var sdTitle = ""
    try {
      if (selectedDCEntity != null) {
        val selDCNo = selectedDCEntity.dcNo
        /* Get the selected article */
        val articleEntity = getArtileListPanel.selectedArticle
        if (articleEntity != null) {
          val artDesc = if (articleEntity.desc == null) "" else articleEntity.desc.trim()
          sdTitle = (mainPage.getKeyVal("artInfoDC") + " " + selDCNo + " " + mainPage.getKeyVal("artInfoArticle") + " " + articleEntity.artNr +
            " " + mainPage.getKeyVal("artInfoVar") + " " + articleEntity.varNr + " " + mainPage.getKeyVal("artInfoBundle") + " "
            + articleEntity.gebiNr + "/ " + artDesc)
        }
      } //end of null check.
    } catch { case e: Exception => log.error("" ,e) }
    sdTitle
  } //end of getModelTitle 

  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: SADCEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = {
        super.onConfigure()
        // this.add(getAttributeModifier(entity))
      }
    }

    msLbl
  } //getMSLabel 

  /**
   * To set the selection data, to capture the  selected article, current art index and current art index on page
   */
  def setSelectionData(item: Item[SADCEntity]) = {
    selectedDCEntity = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _dcmasterList.indexOf(selectedDCEntity)
  }

  /**
   * To get the getMSFloatLabel
   */
  def getFloatLabel(wid: String, model: IModel[Float], entity: SADCEntity): MSLabel[Float] = new MSLabel(wid, model)

  //getBigDecimalLabel 

  /**
   * To launch the store panel for a selected subsystem article number
   */
  def launchStorePanel(target: AjaxRequestTarget): Unit = {
    var subSysNo = -1
    var dcNumber = -1
    try {
      subSysNo = getArtileListPanel.selectedArticle.subSys
      dcNumber = selectedDCEntity.dcNo
      log.debug("Chosen SubsysArtNo:" + subSysNo + " DC Number:" + dcNumber)

      // Get the selected article 
      val selArtEnty = getArtileListPanel.selectedArticle

      // To set the header caption for stock details 
      storeArticleLblInfo = (mainPage.getKeyVal("artInfoArticle") + " " + selArtEnty.artNr + " " + mainPage.getKeyVal("artInfoVar") + " " + selArtEnty.varNr
        + " " + mainPage.getKeyVal("artInfoBundle") + " " + selArtEnty.gebiNr + " " + mainPage.getKeyVal("artInfoDescription") + " " +
        (if (selArtEnty.desc == null) "" else selArtEnty.desc.trim))

      getArtileListPanel.storeArtTile = storeArticleLblInfo

      mainPage.getSAReadGlue.getArtLvlStrComments(selArtEnty.proArtId, mainPage.getSelectedArticle.dcList)

      //  Create required map from the List 
      val dcMap = new HashMap[Int, List[SAStoreEntity]]()
      mainPage.getSelectedArticle.dcList.foreach(ele => {mainPage.setSalesOpenStockInfo(ele.stores,selArtEnty);
      dcMap.put(ele.dcNo, ele.stores.toList)})

      /* To prepare the title of each dc as follows, gives the map[dc_id, dc_title]   
  		 <DCNumber> / Order Factor: <MOQ of WH> || <multiple checkbox>  */
      var dcTitlesMap = mainPage.getSelectedArticle.dcList.groupBy(_.dcNo).mapValues(f => {
        val ordFactor = if (f(0).dcOrderFactor) "X" else " "
        (mainPage.getKeyVal("artInfoDC") + " " + f(0).dcNo + " / " + mainPage.getKeyVal("saOrderFactor") + mainPage.numFormat.format(f(0).dcMoq) + "[" + ordFactor + "]")
      })

      if (dcMap.head._2.size > 0) {

        // Get the Access to the StorePanel and call the method to set the new DCData 
        val storePanel = mainPage.storeBlock.get("saStorePanel").asInstanceOf[SAStorePanel]
        storePanel.storePromoList = mainPage.storePromoList
        //storePanel.setPromoData(selArtEnty.artNr, selArtEnty.varNr, selArtEnty.gebiNr, mainPage.selFLEnty.deliveryDaySID)
        storePanel.setDCData(dcMap, dcTitlesMap, Some(dcNumber), false)

        //storePanel.setArticlesStoresStock(selArtEnty)
       //  To show the store view 
        mainPage.showStoreView(target, selArtEnty.supplierList.filter(enty => enty.getChangeType == StateChangeType.UPDATE).size > 0)
      } else mainPage.showInfoMsg("No Stores available.!", target)

      /*  To set the store save and export button status in next/previous navigation or direct launch, 
	      based on modified/updated store status  8?
     // mainPage.setStoreSaveBtnStatus(selArtEnty.isStoreUpdated(), target)
      if (selArtEnty.isStoreCaclRequired()) {
        mainPage.setStoreSaveBtnStatus(true, target)
        mainPage.setCalcBtnStatus(true, target)
     */
    } catch {
      case e: Exception => {
        log.error("Selected SubSystem and DC Numbers:" + subSysNo + ", " + dcNumber)
        log.error("Failed to launch the store panel:" ,e)
      } //end of case  		
    } //end of try
  } //end of launchStorePanel

  /* Create a modal window component and add it to the Panel */
  var sadModal = new ModalWindow("samodalWindow")
  sadModal.setTitle(mainPage.getKeyVal("stockDetailsTile"))
  this.add(sadModal)

  sadModal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {
      /*target.add(getArtileListPanel.mainwmc)
      //		WARNING - do not add the following - it is done in populateChild
      //      target.add(StockAssignDCPanel.this.dcwmc)
      target.appendJavaScript("var txtfield=$('input.[tabIndex=" + getArtileListPanel.currArtOnPaginatorIndex + "]');$(txtfield).click();")*/
    }
  })

  /**
   * To show Stock Order panel
   */
  def launchStockOrderPanel(target: AjaxRequestTarget, dcEnty: SADCEntity, proArtId: Int ) {
    try {
      val nwStockList = setStockAdlValues(proArtId,dcEnty)
      val stOrdSrch = new SAAddStOrdPanel(mainPage.modal.getContentId(), mainPage.modal, nwStockList, pageRef)
      mainPage.modal.setInitialWidth(820)
      mainPage.modal.setInitialHeight(400)
      mainPage.modal.setContent(stOrdSrch)
      mainPage.openModal(stOrdSrch, target)

    } catch {
      case e: Throwable => log.error("StockDetails Launch Is Failed:" ,e)
    }
  } //end of launchStockOrderPanel
  /**
   * To know whether the given order number is exists in a given list.
   */
  def isOrderExists(lbStockOrderEnty: ListBuffer[SAOrderEntity], orderNo: Long): Boolean = {
    lbStockOrderEnty.filter(_.orderNo.toLong == orderNo).size > 0
  }

  /** To get the stockAssignArtPanel object */
  def getArtileListPanel: SAArtPanel = mainPage.artDcBlock.get("saArtPanel").asInstanceOf[SAArtPanel]

  /** To get the StockAssignmentScreen object */
  def getMainPage: SAScreen = mainPage

  /**To set Additional Stock details like remaining Quantity etc..*/
  def setStockAdlValues(proArtId: Int, dcEnty: SADCEntity) = {
    val nwStockList = ListBuffer[SAAddStOrdRsltEntity]()
    if (proArtId != 0 && dcEnty != null) {
      val stkOrdsList = mainPage.getSAReadGlue.getStkOrdsForSelProjArt(proArtId, DateUtil.getDate(mainPage.selFLEnty.deliveryDaySID), proArtId, dcEnty.dcNo)
      dcEnty.stockList.foreach(stOrd => if(!stkOrdsList.groupBy(_.stOrdNo).keySet.contains(stOrd.orderNo.toLong)) stOrd.ordArtStatus_= (RootAppConstants.STATUS_CLO)) 
      stkOrdsList.foreach(stEnty => {
        if (!isOrderExists(dcEnty.stockList, stEnty.stOrdNo)) nwStockList.+=(stEnty) else {
          val enty = dcEnty.stockList.filter(_.orderNo.toLong == stEnty.stOrdNo).head
          if (enty.changeType == StateChangeType.NONE) { enty.goodsReceivedQuantity_=(stEnty.goodsRec); enty.remainingQuantity_=(stEnty.remQty); enty.tempRemainingQuantity_=(stEnty.remQty); enty.ordArtStatus_= (stEnty.ordArtStatus) }
        }
      })
    }
    nwStockList
  }

  /**
   * To get the selected delivery date, which will be used in stock details to show + symbol for rem.stock.
   */
  def isHistoryData(): Boolean = mainPage.isHistoryData
}//end of class