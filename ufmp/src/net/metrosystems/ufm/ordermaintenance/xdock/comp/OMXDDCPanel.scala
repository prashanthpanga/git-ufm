package net.metrosystems.ufm.ordermaintenance.xdock.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap

import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.CheckBox
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.model.IModel

import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.label.MSFloatLabel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.ufm.common.util.UFMUtils.getRounded2DCSuppMOQ
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.ordermaintenance.xdock.OMXDCalcRoutine
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDArticleEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDDCEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDRoundParamEntity
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDStoreEntity
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootAppConstants.STATUS_WWS
import java.util.Date

class OMXDDCPanel(id: String, var dcmasterList: ListBuffer[OMXDDCEntity], mainPage: OMScreen) extends Panel(id) {
  val selFilterEnty = mainPage.getFilterEntity()
  val isSunConForLeadTimeCorr = RootApp.isSunLeadTimeCorr
  val bbxdLeadTime = RootApp.bbxdLeadTime
  var errorList:ListBuffer[String]=new ListBuffer[String]()
  var calcRoutine = new OMXDCalcRoutine()
  val _dcmasterList: ListBuffer[OMXDDCEntity] = new ListBuffer()
  _dcmasterList.appendAll(dcmasterList.sortWith((a, b) => (a._dcno < b._dcno)))

  /* To capture the selected entity, in DC table, initial is head entity*/
  var selectedDCEntity: OMXDDCEntity = if (dcmasterList != null && dcmasterList.size > 0) dcmasterList.head else null

  var canEditPrOrdQty = false
  
  /* This will be used in store details panel */
  var storeArticleLblInfo = ""

  /* Create the form */
  val omxdDCForm = new Form("omxdDCForm")
  this add (omxdDCForm)

  val dcwmc = new WebMarkupContainer("omxddcwmc")
  dcwmc.setOutputMarkupId(true)
  omxdDCForm.add(dcwmc)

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
  dcwmc add createIndicatingAjaxLink("ordNoLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("updStatusLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("ordStatusLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("distOrdStatusLnk", linkMap)

  dcwmc add createIndicatingAjaxLink("storequantityLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("assignedstockquantityLnk", linkMap)
  dcwmc add createIndicatingAjaxLink("dcdeldateLnk", linkMap)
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
          case ("dcnoLnk") if ascendingSort => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.dcno < a2.dcno) true else false
          case ("dcnoLnk") => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.dcno > a2.dcno) true else false
          case ("dcLnk") if ascendingSort => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.dc < a2.dc) true else false
          case ("dcLnk") => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.dc > a2.dc) true else false
          case ("orderfactorLnk") if ascendingSort => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.moq < a2.moq) true else false
          case ("orderfactorLnk") => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.moq > a2.moq) true else false
          case ("ordNoLnk") if ascendingSort => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.distOrderNo < a2.distOrderNo) true else false
          case ("ordNoLnk") => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.distOrderNo > a2.distOrderNo) true else false
          case ("updStatusLnk") if ascendingSort => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.getUpdStatus < a2.getUpdStatus) true else false
          case ("updStatusLnk") => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.getUpdStatus > a2.getUpdStatus) true else false
          case ("ordStatusLnk") if ascendingSort => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.ordStatus < a2.ordStatus) true else false
          case ("ordStatusLnk") => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.ordStatus > a2.ordStatus) true else false
          case ("distOrdStatusLnk") if ascendingSort => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.distOrdStatus < a2.distOrdStatus) true else false
          case ("distOrdStatusLnk") => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.distOrdStatus > a2.distOrdStatus) true else false
          case ("storequantityLnk") if ascendingSort => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.wishQty < a2.wishQty) true else false
          case ("storequantityLnk") => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.wishQty > a2.wishQty) true else false
          case ("assignedstockquantityLnk") if ascendingSort => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.assQty < a2.assQty) true else false
          case ("assignedstockquantityLnk") => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.assQty > a2.assQty) true else false
          case ("dcdeldateLnk") if ascendingSort => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.dcDelDate.toString() < a2.dcDelDate.toString()) true else false
          case ("dcdeldateLnk") => (a1: OMXDDCEntity, a2: OMXDDCEntity) => if (a1.dcDelDate.toString() > a2.dcDelDate.toString()) true else false

          case _ => (a1: OMXDDCEntity, a2: OMXDDCEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _dcmasterList.appendAll(dcmasterList.sortWith(sortingAlg))
        /* tell the AJAX request target to render the container anew */
        target.add(dcwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxLink
    if (mainPage.getFilterEntity().get.isRushNew && (id.equalsIgnoreCase("updStatusLnk"))) {
      result.setVisible(false)
    }
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /* Create the data view for DC Entities */
  var ldv = new ListDataProvider[OMXDDCEntity](_dcmasterList)
  val omxdDCView = new DataView[OMXDDCEntity]("omxdDcList", ldv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(item: Item[OMXDDCEntity]) {
      /* This WebMarkupContainer will hold a master record and all of the detail records
         * this is necessary if one needs to do something which shall effect a master record
         * and all its detail records e.g. even/odd colorscheme  */
      val wmc = new RowWMC("wmc", item)
      item add wmc

      /* To capture the selected row/object in the dc block */
      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          /* Get the currently selected OMXDDCEntity, as a selected dc entity */
          selectedDCEntity = item.getDefaultModel().getObject().asInstanceOf[OMXDDCEntity]
        }
      })

      /* Get the model object */
      val OMXDDCEntity = item.getModelObject()
      if (mainPage.getFilterEntity().get.dcDeldateMap.contains(OMXDDCEntity.dcno.toString())) OMXDDCEntity.dcDelDate = DateUtil.df.parse(mainPage.getFilterEntity().get.dcDeldateMap.get(OMXDDCEntity.dcno.toString()).get)
        /* Creating columns for the master record in the dc table.
         * dummy columns are necessary, as some columns will have no values in the master record,
         * but it is needed to be able to hide and show the columns */
      wmc.add(getMSLabel("dcno", VarModel(OMXDDCEntity.dcno), OMXDDCEntity))
      wmc.add(getMSLabel("dc", VarModel(OMXDDCEntity.dc), OMXDDCEntity))
      wmc.add(getMSLabel("deliveryDayDC", VarModel(DateUtil.formatDate(OMXDDCEntity.dcDelDate)), OMXDDCEntity))
      wmc.add(getMSLabel("orderfactor", VarModel(OMXDDCEntity.moq), OMXDDCEntity))
      wmc.add(new CheckBox("orderfactorchk", VarModel(OMXDDCEntity.orderFactor, OMXDDCEntity.orderFactor_=)))
      var orderNo=""
      if (OMXDDCEntity.distOrderNo!=0)orderNo=OMXDDCEntity.distOrderNo.toString()
      wmc.add(getMSLabel("ordNo", VarModel(orderNo), OMXDDCEntity))
      wmc.add(getMSLabel("updStatus", VarModel(OMXDDCEntity.getUpdStatus), OMXDDCEntity))
      wmc.add(getMSLabel("ordStatus", VarModel(OMXDDCEntity.ordStatus), OMXDDCEntity))
      wmc.add(getMSLabel("distOrdStatus", VarModel(OMXDDCEntity.distOrdStatus), OMXDDCEntity))
var storequantity=MSAjaxLink("callDCPanelLnk",
        (target: AjaxRequestTarget) => {
          /* Now show StoreScreen Panel and afterwards hide the article and DC block
               by retrieve data for the store panel for the selected article */
          if (mainPage.xdArtPnl.selArtEnty != null) {
            selectedDCEntity = item.getModelObject()
            launchStorePanel(target)
            mainPage.xdBtnPnl.stEnSaveStatus_=(mainPage.xdArtPnl.selArtEnty.getChangeType() != StateChangeType.NONE)
            mainPage.xdPnl.showStoreView(target)
            target.add(mainPage.xdBtnPnl)
          } else {
            log.debug("Select the article from the list of available onces, before launching the store details view")
          } //end of article selection check.
        }, //end of onClick
        (target: AjaxRequestTarget) => {
          target.appendJavaScript("$.unblockUI();")
        } //override protected def getAjaxCallDecorator() = new BlockUIDecorator(true)
        ).add(getMSFloatLabel("storequantity", VarModel(OMXDDCEntity.assQty), 2, OMXDDCEntity))
        
        wmc.add(storequantity)
        OMXDDCEntity.modifiedAssignQty=storequantity
     // var assQtyMSCSettings = (MSCompSettings(() => true, () => true))
        var assQtyMSCSettings = if(mainPage.getFilterEntity.get.isRushNew) (MSCompSettings(() => true, () => true)) else (MSCompSettings(() => true,
            () => (mainPage.isValiduser && (mainPage.xdArtPnl.selArtEnty.distDelDay.compareTo(new Date()) >= 0 || (DateUtil.isSameDay(new Date(), mainPage.xdArtPnl.selArtEnty.distDelDay) && !RootAppConstants.STATUS_GRE.equals(mainPage.xdArtPnl.selArtEnty.distOrdStatus) )) &&
          (canEditPrOrdQty || mainPage.xdArtPnl.selArtEnty.changeType == StateChangeType.ADD || mainPage.xdArtPnl.selArtEnty.distUpdStatus.equals(RootAppConstants.STATUS_ADD)) && 
              (OMXDDCEntity.getUpdStatus!=STATUS_WWS&&OMXDDCEntity.distOrdStatus!=STATUS_WWS&&mainPage.xdArtPnl.selArtEnty.ordStatus!=STATUS_WWS&&OMXDDCEntity.ordStatus!=STATUS_WWS) &&
          (mainPage.xdArtPnl.selArtEnty.isEditable(mainPage.getFilterEntity().get.isBbxdType))))) 
      wmc.add(textBox("assignedstockquantity", OMXDDCEntity.assQty, OMXDDCEntity.assQty_=, classOf[Float], item.getIndex(), assQtyMSCSettings, VarModel(OMXDDCEntity.assQty, OMXDDCEntity.assQty_=), wmc).add(
        new AjaxEventBehavior("onfocus") {
          def onEvent(target: AjaxRequestTarget) {
            /* Get the currently selected OMXDDCEntity, as a selected dc entity */
            selectedDCEntity = item.getDefaultModel().getObject().asInstanceOf[OMXDDCEntity]
          }
        }))

      item add wmc
    } //end of populateItem
  } //end of DataView
  dcwmc.add(omxdDCView)
  dcwmc.add(new TableClickSelectionBehavior("#dcList"))
  dcwmc.add(new TableHighlightBehavior("#dcList"))
  
  /**
   * To get the getMSFloatLabel
   */
  def getMSFloatLabel(wid: String, model: IModel[Float], decPoints: Int, entity: OMXDDCEntity): MSFloatLabel = {
    var msLbl = new MSFloatLabel(wid, model, decPoints) {
      override def onConfigure() = {
        super.onConfigure()
       // this.add(getAttributeModifier(entity))
      }
    }

    msLbl
  } //getMSFloatLabel
  
  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: OMXDDCEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = {
        super.onConfigure()
       // this.add(getAttributeModifier(entity))
      }
    }

    msLbl
  } //getMSLabel 


  /**
   * To launch the store panel for a selected subsystem article number
   */
  def launchStorePanel(target: AjaxRequestTarget): Unit = {
    var dcNumber = -1
    var subSysNo = -1
    var stViewData = HashMap[Int, List[OMXDStoreEntity]]()
    var selArtEnty: OMXDArticleEntity = null
    var multipleOrdersWithDc: Boolean = false
    val ordersWithMultipleDcs = HashMap[Long, List[OMXDStoreEntity]]()
    try {
      //selArtEnty = mainPage.xdArtPnl.selArtEnty
      val currentArtindex = mainPage.xdArtPnl._masterList.indexOf(mainPage.xdArtPnl.getCurrentIndexArticle)
      selArtEnty = mainPage.xdArtPnl._masterList(currentArtindex)
      dcNumber = selectedDCEntity.dcno
      subSysNo = selArtEnty.subSysNo
       val suppOrdFactor = if (selArtEnty.suppOrdFactor) "X" else " "
      /* Set the article title information in store view */
      mainPage.xdArtPnl.storeArtTile = ((if(!mainPage.getFilterEntity().get.isRushNew) mainPage.getKeyVal("omOrderNo")+ selectedDCEntity.distOrderNo + " " else "")+mainPage.getKeyVal("artInfoArticle") + selArtEnty.art + " " + mainPage.getKeyVal("artInfoVar") + selArtEnty.variant + " " + mainPage.getKeyVal("artInfoBundle") +
        selArtEnty.gebi + " " + mainPage.getKeyVal("artInfoDescription") + (if (selArtEnty.artDesc == null) "" else selArtEnty.artDesc.trim)
        + " / " + mainPage.getKeyVal("moqMultiple") + mainPage.numFormat.format(selArtEnty.suppMoq) + "[" + suppOrdFactor + "]")
      //mainPage.xdStPnl.setPromoData(selArtEnty.art, selArtEnty.variant, selArtEnty.gebi, DateUtil.toSqlDate(mainPage.xdArtPnl.selFLEnty.get.delDayFrom))

      mainPage.xdArtPnl.storePromoSet.groupBy(_._1).get(selArtEnty.avg) match {
        case Some(x) =>
          x.foreach(ele => mainPage.xdStPnl.storePromoList += ele._2)
        case None => //
      } 
        /*val result = selArtEnty.dcEntities.filter(ele => ele.distOrderNo==selectedDCEntity.distOrderNo)
       val dcEntites = selArtEnty.dcEntities.count(_.dcno==dcNumber) > 1 match {
          case true => selArtEnty.dcEntities.filterNot {_.dc==dcNumber} ++ result
          case false => selArtEnty.dcEntities
        }*/
       selArtEnty.dcEntities.foreach(seldc => {
         selArtEnty.dcEntities.count(_.dcno == seldc.dcno) > 1 match {
          case true  => multipleOrdersWithDc = true
          case false =>
        }
       })
       selArtEnty.dcEntities.foreach { seldc => 
         if(multipleOrdersWithDc){
        var dcTitle: String = seldc.dcno + ""
        mainPage.xdArtPnl.setSalesOpenStockInfo(seldc.stEntities, selArtEnty);
        ordersWithMultipleDcs.++=(Map(seldc.distOrderNo -> seldc.stEntities.toList))
            val ordFactor = if (seldc.orderFactor) "X" else " "
            dcTitle = (mainPage.getKeyVal("artInfoDC") + " " + seldc.dcno + " / " + mainPage.getKeyVal("omOrderNo")+ seldc.distOrderNo + " / " + mainPage.getKeyVal("saOrderFactor") + mainPage.numFormat.format(seldc.moq) + "[" + ordFactor + "]"
              + " / " + mainPage.getKeyVal("ordQtyLnk") + ": " + mainPage.numFormat.format(seldc.assQty))
             mainPage.xdStPnl.setDCData(stViewData, Map(seldc.distOrderNo -> dcTitle), ordersWithMultipleDcs, Some(selectedDCEntity.distOrderNo), isMultipleOrders = multipleOrdersWithDc)
         }else{
        var dcTitle: String = seldc.dcno + ""
        mainPage.xdArtPnl.setSalesOpenStockInfo(seldc.stEntities, selArtEnty);
        stViewData.++=(Map(seldc.dcno -> seldc.stEntities.toList))
        val ordFactor = if (seldc.orderFactor) "X" else " "
        dcTitle = (mainPage.getKeyVal("artInfoDC") + " " + seldc.dcno + " / "+ mainPage.getKeyVal("omOrderNo")+ seldc.distOrderNo + " / "  + mainPage.getKeyVal("saOrderFactor") + mainPage.numFormat.format(seldc.moq) + "[" + ordFactor + "]"
            + " / " + mainPage.getKeyVal("ordQtyLnk") + ": " + mainPage.numFormat.format(seldc.assQty))
        mainPage.xdStPnl.setDCData(stViewData, Map(seldc.dcno.toLong -> dcTitle), HashMap[Long, List[OMXDStoreEntity]](), Some(dcNumber.toLong), false)
      }
       }
    } catch {
      case e: Exception => {
        log.error("Selected SubSystem and DC Numbers:" + subSysNo + ", " + dcNumber)
        log.error("Failed to launch the store panel:", e)
      } //end of case     
    } //end of try
    } //end of launchStorePanel
   /**
   *  This method creates an ajax enabled input field
   */

  def textBox[T](markupid: String, getter: => T, setter: T => Unit, cls: java.lang.Class[T], index: Int, settings: MSCompSettings, model: IModel[T], container: WebMarkupContainer): MSRichGenTextField[T] = {
    // val textField = MSRichGenTextField(markupid, VarModel(getter, setter), cls)(settings)
    val textField = MSRichGenTextField(markupid, model, container)(settings)
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        if (mainPage.xdArtPnl.selArtEnty != null) {
          doRunDCCalculation(target, selectedDCEntity, mainPage.xdArtPnl.selArtEnty)
          target.add(textField)
          target.add(selectedDCEntity.modifiedAssignQty)
            target.add(mainPage.xdArtPnl.selArtEnty.artlevelSel)
         
          target.appendJavaScript("$('input[tabindex=" + (index + 10000 + 1) + "]').select();")
        } //end of null check.  
      }
    })
    
    /* For history data user can not change the assigned qty */
    textField.setEnabled(true)
    textField.add(new AttributeModifier("tabindex", (index + 10000) + "")  )
    val js = "{$('#dcList').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js)))  
    textField
  } //end of textBox
  
  /**
   * To run the DC calculation
   */
  def doRunDCCalculation(target: AjaxRequestTarget, dcEnty: OMXDDCEntity, artEnt: OMXDArticleEntity): Unit = {
    try {
      dcEnty.assQty > 0 match {
        case true => {
          /* Run calc routine at dc level */
          val roundParams = OMXDRoundParamEntity(dcEnty.assQty, dcEnty.moq, dcEnty.orderFactor, artEnt.suppMoq, artEnt.suppOrdFactor)
          val resultMoq = getRounded2DCSuppMOQ(roundParams)
          (mainPage.getFilterEntity().get.getDistributionKey, mainPage.yellowPanel.modalpanel.filterEnty.isPreferredSt) match {
            case (true, false) | (true, true) =>
              dcEnty.assQty = (0f)
              artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine, dcEnty, isPreferredSt = mainPage.yellowPanel.modalpanel.filterEnty.isPreferredSt)
              dcEnty.assQty = resultMoq
              artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine, dcEnty, isPreferredSt = mainPage.yellowPanel.modalpanel.filterEnty.isPreferredSt, isDistributionKey = selFilterEnty.get.getDistributionKey)
              dcEnty.assQty = dcEnty.stEntities.foldLeft(0f)(_+_.distQty)
            case (false, true) | (false, false) =>
              if (!mainPage.getFilterEntity.get.getDistributionKey && !mainPage.yellowPanel.modalpanel.filterEnty.isPreferredSt && mainPage.getFilterEntity.get.disOrdTyp == RootAppConstants.BBXD_TYP) {
                dcEnty.assQty = (0f)
                artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine, dcEnty, isPreferredSt = mainPage.yellowPanel.modalpanel.filterEnty.isPreferredSt)
                dcEnty.assQty = resultMoq
                artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine, dcEnty, isPreferredSt = mainPage.yellowPanel.modalpanel.filterEnty.isPreferredSt, isBBXD = true)
                dcEnty.assQty = dcEnty.stEntities.foldLeft(0f)(_ + _.distQty)
              } else {
                dcEnty.assQty = (0f)
                artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine, dcEnty, isPreferredSt = mainPage.yellowPanel.modalpanel.filterEnty.isPreferredSt)
                dcEnty.assQty = resultMoq
                artEnt.doRunCalcRoutineForRush(artEnt.ARTICLE, calcRoutine, dcEnty, isPreferredSt = mainPage.yellowPanel.modalpanel.filterEnty.isPreferredSt)
                dcEnty.assQty = dcEnty.stEntities.foldLeft(0f)(_ + _.distQty)
              }
          }

          artEnt.ordQty = (artEnt.dcEntities.foldLeft(0f)(_ + _.assQty))

       
          /*  To refresh the calculated/updated DC values if the calculation is done from DC text field */
          // getArticleListPanel.populateChildRecords(target, mainPage.xdArtPnl.selectedArticle)          
          /*  To set the button status if any */
          artEnt.ordQty > 0 match {
            case true => {
              mainPage.xdBtnPnl.artEnSaveStatus_=(true); mainPage.xdBtnPnl.artEnNotifyStatus_=(true); mainPage.xdBtnPnl.artEnExportStatus_=(true)
            }
            case false => /* Do nothing */
          }
          
            /* To view the updated values */
           target.add(mainPage.xdBtnPnl.artwmc)

        }
        case _ => {
          dcEnty.stEntities.filter(_.distQty > 0).foreach(st => { st.distQty_=(0f); st.setChangeType(StateChangeType.UPDATE) })
          artEnt.ordQty = (artEnt.dcEntities.foldLeft(0f)(_ + _.assQty))
          artEnt.ordQty > 0 match {
            case true => {
              target.add(artEnt.artlevelSel)
              mainPage.xdBtnPnl.artEnSaveStatus_=(true); mainPage.xdBtnPnl.artEnNotifyStatus_=(true); mainPage.xdBtnPnl.artEnExportStatus_=(true)
              target.add(mainPage.xdBtnPnl.artwmc)
            }
            case false => {
              /* UFM-541 Misbehaving the Save button for the default selection */
              target.add(artEnt.artlevelSel);mainPage.xdBtnPnl.artEnSaveStatus_=(true)
              if(!mainPage.xdPnl.isNewStatusExistsForRush()){ 
                mainPage.xdBtnPnl.artEnNotifyStatus_=(false); mainPage.xdBtnPnl.artEnExportStatus_=(false)}
              target.add(mainPage.xdBtnPnl.artwmc)
              
            }
          }
        }
      }

    } catch { case e: Exception => log.error("Unable to get do DC calculation:", e) }
  }

}//end of class {

