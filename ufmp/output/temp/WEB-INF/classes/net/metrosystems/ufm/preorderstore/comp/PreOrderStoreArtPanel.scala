package net.metrosystems.ufm.preorderstore.comp

import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.LinkedHashMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.list.ListItem
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreArtikelEntity
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreDelDayEntity
import org.apache.wicket.markup.html.list.ListView
import net.metrosystems.base.web.behavior.PreOrderTableHighlightBehavior
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import net.metrosystems.base.web.behavior.PreOrderTableClickSelectionBehavior
import net.metrosystems.ufm.preorderstore.PreOrderStoreScreen
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreInfoEntity
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import org.apache.wicket.markup.ComponentTag
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.component.MSPreOrderPageNavigatorWithSizeControl
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreDefinitionEntity
import java.util.Date
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer

class PreOrderStoreArtPanel(id: String, definitionEnty: PreOrderStoreDefinitionEntity, ms: PreOrderStoreScreen) extends Panel(id) {
  val Pid = ms.Pid
  var TarQty = 0f
  var max = 0
  val preOrderStoreArtForm = new Form("artpanelform")
  add(preOrderStoreArtForm)
  preOrderStoreArtForm.setOutputMarkupId(true)

  val defWmc = new WebMarkupContainer("wmc")
  defWmc.setOutputMarkupId(true)
  preOrderStoreArtForm.add(defWmc)

  val session = getSession().asInstanceOf[RootSession]
  var maxCheck = false
  var isArtOrderable = false
  var tabIndex = 1
  var pageSize = 10
  var selectedRow = 0
  var maxtextBoxes = 0
  val loadtable = "$(document).ready(function(){highletTable();normalizeTable();});"

  /**main list*/
  var masterList = ListBuffer[PreOrderStoreArtikelEntity]()
  /** Temp list will be used for sorting */
  var tempList = ListBuffer[PreOrderStoreArtikelEntity]()

  def sortingEntites(artList: ListBuffer[PreOrderStoreArtikelEntity]) = {
    masterList.clear()
    /**sorting the articles based on quantity*/
    val _tempQtyList = artList.filter(ele => ele.delDaysList.filter(_.getQty > 0).size > 0).sortWith((a, b) => (a.artNr < b.artNr))
    masterList.++=:((artList diff _tempQtyList).sortWith((a, b) => (a.artNr < b.artNr))).++=(_tempQtyList)
  }

  sortingEntites(definitionEnty.artList)
  
   /**Definition Panel*/
  val defList = ListBuffer[PreOrderStoreDefinitionEntity]()
  defList.++=(ListBuffer(definitionEnty))

  val defLdv = new ListDataProvider[PreOrderStoreDefinitionEntity](defList)

  val defDataView = new DataView[PreOrderStoreDefinitionEntity]("storeList", defLdv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(item: Item[PreOrderStoreDefinitionEntity]) {
      val rowWmc = new RowWMC("wmc2", item)
      rowWmc.setOutputMarkupId(true)

      val definitionEnty = item.getModelObject()

      rowWmc add (MSLabel("salesPeriodFrom", VarModel(getDateFormat(definitionEnty.salesPeriodFrom))))

      rowWmc add (MSLabel("salesPeriodTo", VarModel(getDateFormat(definitionEnty.salesPeriodTo))))

      rowWmc add (MSLabel("number", VarModel(definitionEnty.currentWeek)))

      rowWmc add (MSLabel("capturePeriodFrom", VarModel(getDateFormat(definitionEnty.capturePeriodFrom))))

      rowWmc add (MSLabel("capturePeriodTo", VarModel(getDateFormat(definitionEnty.capturePeriodTo))))

      rowWmc add (MSLabel("cot", VarModel(definitionEnty.cot)))

      rowWmc add (MSLabel("description", VarModel(definitionEnty.description)))

      rowWmc add (MSLabel("id", VarModel(definitionEnty.periodId)))

      rowWmc add (MSLabel("store", VarModel(definitionEnty.getStatus)))

      item add rowWmc
    }
  }

  def getDateFormat(date: Date): String = date match {
    case null => ""
    case _    => session.dateFormat.format(date)
  }

  defWmc.add(defDataView)
  defWmc.add(new TableHighlightBehavior("#pageList"))
  
  
   /**Article Panel*/
  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  preOrderStoreArtForm.add(mainwmc)

  var selectedArticle: PreOrderStoreArtikelEntity = null

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]()

  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artDesLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("commentLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("moqLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("buyingbundleQtyLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("packTypLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("specialPriceLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("buyingPriceLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("remLimitLnk", linkMap)
  
  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    var ascendingSort = true
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /** Clear and append the existing mainPage list to temp list*/
        tempList.clear(); tempList.appendAll(masterList); masterList.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/

        var sortingAlg = this.getId() match {
          case ("artnoLnk") if ascendingSort => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.artNr < a2.artNr) true else false
          case ("artnoLnk") => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.artNr > a2.artNr) true else false

          case ("varnoLnk") if ascendingSort => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.varNr < a2.varNr) true else false
          case ("varnoLnk") => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.varNr > a2.varNr) true else false

          case ("bundleNoLnk") if ascendingSort => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.gebiNr < a2.gebiNr) true else false
          case ("bundleNoLnk") => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.gebiNr > a2.gebiNr) true else false

          case ("artDesLnk") if ascendingSort => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.getArtDesc < a2.getArtDesc) true else false
          case ("artDesLnk") => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.getArtDesc > a2.getArtDesc) true else false

          case ("commentLnk") if ascendingSort => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.comment < a2.comment) true else false
          case ("commentLnk") => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.comment > a2.comment) true else false

          case ("moqLnk") if ascendingSort => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.getMOQ < a2.getMOQ) true else false
          case ("moqLnk") => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.getMOQ > a2.getMOQ) true else false

          case ("buyingbundleQtyLnk") if ascendingSort => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.getBuyingBdlQty < a2.getBuyingBdlQty) true else false
          case ("buyingbundleQtyLnk") => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.getBuyingBdlQty > a2.getBuyingBdlQty) true else false

          case ("packTypLnk") if ascendingSort => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.getPT < a2.getPT) true else false
          case ("packTypLnk") => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.getPT > a2.getPT) true else false

          case ("specialPriceLnk") if ascendingSort => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.specialPr < a2.specialPr) true else false
          case ("specialPriceLnk") => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.specialPr > a2.specialPr) true else false

          case ("buyingPriceLnk") if ascendingSort => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.buyingPr < a2.buyingPr) true else false
          case ("buyingPriceLnk") => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.buyingPr > a2.buyingPr) true else false
          
          case ("remLimitLnk") if ascendingSort => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.remLimit < a2.remLimit) true else false
          case ("remLimitLnk") => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => if (a1.remLimit > a2.remLimit) true else false
          
          case _ => (a1: PreOrderStoreArtikelEntity, a2: PreOrderStoreArtikelEntity) => true
        } // end of match case

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        masterList.appendAll(tempList.sortWith(sortingAlg))

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
        target.appendJavaScript(loadtable + "$('input[tabindex=1]').select();")
      }
    }
    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  }

  var ldv = new ListDataProvider[PreOrderStoreArtikelEntity](masterList)

  var artListDataView = new DataView[PreOrderStoreArtikelEntity]("artList", ldv) {
    @Override
    def populateItem(item: Item[PreOrderStoreArtikelEntity]) {

      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          selectedRow = item.getIndex() + 1
        }
      })
      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */
      val wmc = new RowWMC("wmc", item)
      wmc.setOutputMarkupId(true)
      item add wmc

      val preOrderArtEntity = item.getModelObject()

      wmc.add(new MSLabel("artnr", VarModel(preOrderArtEntity.artNr)).setVisible(linkMap.get("artnoLnk").get.isVisible()))
      wmc.add(new MSLabel("varnr", VarModel(preOrderArtEntity.varNr)).setVisible(linkMap.get("varnoLnk").get.isVisible))
      wmc.add(new MSLabel("bundleNr", VarModel(preOrderArtEntity.gebiNr)).setVisible(linkMap.get("bundleNoLnk").get.isVisible))
      /*val artDesc = new MSLabel("artDesc", VarModel(if (preOrderArtEntity.getArtDesc != null && preOrderArtEntity.getArtDesc.size > 10) preOrderArtEntity.getArtDesc.substring(0, 10) else preOrderArtEntity.getArtDesc))*/
/*val artDesc = new MSLabel("artDesc", VarModel(if (preOrderArtEntity.getArtDesc != null) preOrderArtEntity.getArtDesc))*/
      wmc.add(new MSLabel("artDescWmc", VarModel(if (preOrderArtEntity.getArtDesc != null) preOrderArtEntity.getArtDesc else "")).setVisible(linkMap.get("artDesLnk").get.isVisible))
     /* val articleDescriptionLnk = MSAjaxLink("articleDescriptionLnk",
        (target: AjaxRequestTarget) => {

        })(MSCompSettings(() => true, () => false))
      articleDescriptionLnk.add(artDesc.setVisible(linkMap.get("artDesLnk").get.isVisible))
      val artDescWmc = MSWebMarkupContainer("artDescWmc", preOrderArtEntity.getArtDesc)
      artDescWmc.setOutputMarkupId(true)
      artDescWmc.setOutputMarkupPlaceholderTag(true)
      artDescWmc.add(articleDescriptionLnk)*/
      //wmc add artDescWmc
      wmc.add(new MSLabel("comment", VarModel(preOrderArtEntity.comment)).setVisible(linkMap.get("commentLnk").get.isVisible))
      wmc.add(new MSLabel("moq", VarModel(preOrderArtEntity.getMOQ)).setVisible(linkMap.get("moqLnk").get.isVisible))
      wmc.add(new MSCheckBox("moqFactor", VarModel(preOrderArtEntity.getMOQFactor)).setVisible(linkMap.get("moqLnk").get.isVisible))
      wmc.add(new MSLabel("buyingbundleQty", VarModel(preOrderArtEntity.getBuyingBdlQty)).setVisible(linkMap.get("buyingbundleQtyLnk").get.isVisible))
      wmc.add(new MSLabel("pt", VarModel(preOrderArtEntity.getPT)).setVisible(linkMap.get("packTypLnk").get.isVisible))
      wmc.add(new MSLabel("salesprice", VarModel(preOrderArtEntity.specialPr)).setVisible(linkMap.get("specialPriceLnk").get.isVisible))
      wmc.add(new MSLabel("buyingprice", VarModel(preOrderArtEntity.buyingPr)).setVisible(linkMap.get("buyingPriceLnk").get.isVisible))
      val remlimit = new MSLabel("remLimit", VarModel(preOrderArtEntity.remLimit)).setVisible(linkMap.get("remLimitLnk").get.isVisible)
      wmc.add(remlimit)
      var deldate = new Date()
      preOrderArtEntity.delDaysList.foreach(ele=>{
       deldate = ele.delDay
      })
      val TargetQtyMaxCheck = ms.getPreOrderStoreGlue().getTargetQtyMaxCheck(ms.getSelFilterEntity().puar,preOrderArtEntity.artNr,preOrderArtEntity.varNr,preOrderArtEntity.gebiNr,Pid,deldate)
      TargetQtyMaxCheck.foreach(ele=>{
        if(ele._2==0){
          remlimit.setVisible(false)
        }
      })
      wmc.add(new MSLabel("slHead", VarModel("Sales Days")))
      wmc.add(new MSLabel("delHead", VarModel("Del Days")))
      wmc.add(new MSLabel("qtyHead", VarModel("")))
      val salesDayLv = new ListView("salesDayRV", preOrderArtEntity.delDaysList.sortWith((a, b) => a.salesDay.before(b.salesDay))) {
        def populateItem(listItme: ListItem[PreOrderStoreDelDayEntity]) {
          val salesDayEnty = listItme.getModelObject()
          val salesDay = if (salesDayEnty.salesDay != null) session.dateFormat.format(salesDayEnty.salesDay) else ""
          listItme.add(new MSLabel("salesDay", VarModel(salesDay)))
        }
      }
      wmc add (salesDayLv)

      val delDayLv = new ListView("delDayLV", preOrderArtEntity.delDaysList.sortWith((a, b) => a.salesDay.before(b.salesDay))) {
        def populateItem(listDeldayItem: ListItem[PreOrderStoreDelDayEntity]) {
          val delDayEnty = listDeldayItem.getModelObject()
          val delDay = if (delDayEnty.delDay != null) session.dateFormat.format(delDayEnty.delDay) else ""
          listDeldayItem.add(new MSLabel("delDay", VarModel(delDay)))
        }
      }

      wmc add delDayLv
      maxtextBoxes += preOrderArtEntity.delDaysList.sortWith((a, b) => a.salesDay.before(b.salesDay)).size
      val qtyLv = new ListView("orderQtyLV", preOrderArtEntity.delDaysList.sortWith((a, b) => a.salesDay.before(b.salesDay))) {
        def populateItem(orderQtyItem: ListItem[PreOrderStoreDelDayEntity]) {
          val orderQty = orderQtyItem.getModelObject()
          val odQty = orderQty.storeList.groupBy(_.sid).contains(ms.getSelFilterEntity().sid.split(",")(0).trim()) match {
            case true  => orderQty.storeList.groupBy(_.sid).get(ms.getSelFilterEntity().sid).get.head
            case false => PreOrderStoreInfoEntity(preOrderArtEntity.avg, 0, 0, ms.getSelFilterEntity().sid, 0, 0f, 0)
          }
          val model = VarModel(orderQty.getQty, orderQty.setQty_=)
          //orderQtyItem.add(createTextField("qty", model, preOrderArtEntity, orderQty, item))
          if(preOrderArtEntity.remLimit==0f && orderQty.getQty==0f){
            if (TargetQtyMaxCheck.nonEmpty){
            TargetQtyMaxCheck.foreach(ele=>{
              if(ele._2 == 1){
                maxCheck = true
                var settingss = if(maxCheck) {MSCompSettings(() => true, () => false)} else MSCompSettings(() => true, () => isArtOrderable)
               orderQtyItem.add(createTextField("qty", model,2,settingss, preOrderArtEntity, orderQty, item))
              }
              else{
                var settings =  MSCompSettings(() => true, () => isArtOrderable)
          orderQtyItem.add(createTextField("qty", model,2,settings, preOrderArtEntity, orderQty, item))
              }
            })
          }
            else 
            {
                //TargetQtyMaxCheck returned empty, still add text field
                val settings = MSCompSettings(() => true, () => isArtOrderable)
                  orderQtyItem.add(createTextField("qty", model, 2, settings, preOrderArtEntity, orderQty, item))
            }
          }
          else{
          var settings =  MSCompSettings(() => true, () => isArtOrderable)
          orderQtyItem.add(createTextField("qty", model,2,settings, preOrderArtEntity, orderQty, item))
          }
        }
      }
      wmc add qtyLv
      item add wmc
    }
  }
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artListDataView.setItemsPerPage(pageSize)
  mainwmc.add(artListDataView)

  mainwmc.add(new PreOrderTableClickSelectionBehavior("#pageList"))
  mainwmc.add(new PreOrderTableHighlightBehavior("#pageList"))
  var artListPager = new MSPreOrderPageNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>
      {
        /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
     To re render the screen with same columns when user launches the screen next time.  */
        ms.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
        c.setVisible(s)
      },this.getClass.getSimpleName) {
    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      ms.removeMsg(target)
      super.onAjaxEvent(target)
      maxtextBoxes = 0
      tabIndex = 1
      doInitialize
      mainwmc.add(artListDataView)
      target add preOrderStoreArtForm
      // First record in the current page is treated as selected parent this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript(loadtable + "$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  } //end of artListPager
  mainwmc.add(artListPager)
  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      target.appendJavaScript("$('input[name=next]').click();")
    }
  }
  add(abstrBehave)

  /**
   * Creation of textfield and onchange event
   */
  def createTextField[T](markupID: String, model: IModel[Float],scale:Int,settings: MSCompSettings, preOrderArtEntity: PreOrderStoreArtikelEntity, delDayEnty: PreOrderStoreDelDayEntity, item: Item[PreOrderStoreArtikelEntity]): MSRichGenTextField[_] = {
    val textField = MSRichFloatTextField(markupID, VarModel(delDayEnty.getQty, delDayEnty.setQty_=), scale) (settings)/* {
      MSCompSettings(() => true, () => isArtOrderable)
    }*/
    textField.add(new AttributeModifier("tabindex", tabIndex + ""))
    tabIndex = tabIndex + 1
    delDayEnty.tabIndexValue = tabIndex
    val getQuantityForAVG = ms.getPreOrderStoreGlue().getQuantitiesPreOrdStore(ms.selFLEnty.puar,preOrderArtEntity.avg.artNo,preOrderArtEntity.avg.varNo,preOrderArtEntity.avg.gebNo,Pid,delDayEnty.delDay)
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        val TargetQtyMaxCheckk = ms.getPreOrderStoreGlue().getTargetQtyMaxCheck(ms.selFLEnty.puar,preOrderArtEntity.avg.artNo,preOrderArtEntity.avg.varNo,preOrderArtEntity.avg.gebNo,Pid,delDayEnty.delDay)
      TargetQtyMaxCheckk.foreach(ele=>{
        TarQty = ele._1
        max = ele._2
      })
        /*if(TarQty!=0f && max ==1){
          if(delDayEnty.getQty > 0 && delDayEnty.getQty > (getQuantityForAVG+preOrderArtEntity.remLimit)){
            delDayEnty.setQty_=(getQuantityForAVG+preOrderArtEntity.remLimit)
             ms.showInfoMsg("Store qty adjusted to " +delDayEnty.getQty+ " for A|V|G"+" : "+preOrderArtEntity.avg.artNo+"|"+preOrderArtEntity.avg.varNo+"|"+preOrderArtEntity.avg.gebNo+" as it is exceeded the remaining limit", target); 
          }
        else{
          if (preOrderArtEntity.getMOQFactor && delDayEnty.getQty > 0) delDayEnty.setQty_=(UFMUtils.getRounded2MOQNew(delDayEnty.getQty.toFloat, preOrderArtEntity.getMOQ, preOrderArtEntity.getMOQFactor))
        else if (delDayEnty.getQty > 0 && delDayEnty.getQty < preOrderArtEntity.getMOQ) delDayEnty.setQty_=(preOrderArtEntity.getMOQ)
        }
        }
        else{*/
               if (preOrderArtEntity.getMOQFactor && delDayEnty.getQty > 0) delDayEnty.setQty_=(UFMUtils.getRounded2MOQNew(delDayEnty.getQty.toFloat, preOrderArtEntity.getMOQ, preOrderArtEntity.getMOQFactor))
        else if (delDayEnty.getQty > 0 && delDayEnty.getQty < preOrderArtEntity.getMOQ) delDayEnty.setQty_=(preOrderArtEntity.getMOQ)
        
       //}
        val sidMap = delDayEnty.storeList.groupBy(_.sid)
        sidMap.isDefinedAt(ms.getSelFilterEntity().sid.split("-")(0).trim) match {
          case true  => sidMap.get(ms.getSelFilterEntity().sid.split("-")(0).trim).get.head.setStoreQty_=(delDayEnty.getQty)
          case false =>
        }
        target add textField

        ms.getButtonPanel.setSaveButtonStatus(true, target)
        target add ms.getButtonPanel
      }
    })

    if (item.getIndex() + 1 == pageSize) {
      val javaScript =
        " if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          " } "

      if (maxtextBoxes == delDayEnty.tabIndexValue) textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }
    val selectjs = "{$('#pageList').find('.selected').removeClass('selected');$(this).closest('tr').addClass('selected');$(this).closest('tr').prevAll('tr').addClass('selected');$(this).select(); }"
    textField.add(new AttributeModifier("onfocus", VarModel(selectjs)))
    textField
  } //end of createTextField
  def doInitialize = {
    (definitionEnty.artList.size > 0) match {
      case true => selectedArticle = definitionEnty.artList.head
      case _    => /* Nothing to do */
    }
  } // end of doInitialize

}