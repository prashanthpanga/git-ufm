package net.metrosystems.ufm.ordermaintenance.stocord.comp

import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import scala.collection.JavaConversions._
import net.metrosystems.ufm.ordermaintenance.OMScreen
import net.metrosystems.ufm.generalparameter.comp.CreateCutoffTimePanel
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSIndicatingAjaxSortLink
import org.apache.wicket.model.IModel
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import org.apache.wicket.markup.repeater.data.ListDataProvider
import net.metrosystems.ufm.generalparameter.entity.PurchaseAreaTabGlue
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.repeater.Item
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOArticleEntity
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.web.component.label.MSLabel
import java.util.Date
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.ufm.ordermaintenance.stocord.entity.OMSOOrderEntity
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior }
import org.apache.wicket.AttributeModifier
import org.apache.wicket.model.Model
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.ordermaintenance.stocord.OMSOButtonPanel
import net.metrosystems.base.web.component.label.MSFloatLabel
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import net.metrosystems.ufm.common.util.UFMUtils.getOneDicimalFunction
import scala.math._


/**
 * A panel component related to ord type "STOC"
 */
class OMSOPanel(id: String, loggedInUserId: String, ms: OMScreen) extends OMSOBasePanel(id, loggedInUserId, ms) {
  var artList: ListBuffer[OMSOArticleEntity] = new ListBuffer()
  loadInitialData
  /*Tab Index for Qty and Price fields*/
  var qtyTabIndex = 0
  var priceTabIndex = 1
    ordList.foreach(ordEle => {
       priceTabIndex += ordEle.articles.size
    })
    
  var canEditPriceOrdQty = false;
  //var canEditPrice  = false;
  
  val artWmc = new WebMarkupContainer("artWmc")
  artWmc.setOutputMarkupId(true)
  artWmc.setOutputMarkupPlaceholderTag(true)
  ordWmc.add(artWmc)

   val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.debug("called AbstactDefaultBehavior ... ")
      target.appendJavaScript("$('input[name=next]').click();")
    }
  }
  add(abstrBehave)
  
  var selectedArt: OMSOArticleEntity = null

  /* Temp list will be used for sorting */
  var tempArtLiBuf = new ListBuffer[OMSOArticleEntity]

  /* Select all articles check box component and function */
  var isAllArtsSelected = false
  MSAjaxCheckBox("selAllArticles", VarModel(isAllArtsSelected,
    (bool: Boolean) => {
      isAllArtsSelected_=(bool);
      artList.foreach(art => { if(art.isSelectable) art.isSelected_=(isAllArtsSelected) else art.isSelected_=(false) })
    }),
    (target: AjaxRequestTarget) => { target add artWmc }, artWmc) (MSCompSettings(() => true ,() => (ms.isValiduser)))

  /* Create table header List */
  var artLinkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  artWmc add createArtIndAjaxLink("sgNoLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("merchGrp", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("artNoLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("varNoLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("gebiNoLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("descLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("sortTextLink", artLinkMap, classOf[Int])
  var sizetext=createArtIndAjaxLink("sizeTextLink", artLinkMap, classOf[Int])
  artWmc add sizetext
  artWmc add createArtIndAjaxLink("cbbLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("ptLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("supNoLnk", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("newOrdNoLnk", artLinkMap, classOf[Int])

  artWmc add createArtIndAjaxLink("subSysNoLink", artLinkMap, classOf[Int])

  artWmc add createArtIndAjaxLink("phyQtyLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("assQtyLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("remQtyLink", artLinkMap, classOf[Int])

  artWmc add createArtIndAjaxLink("ordQtyLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("priceLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("moqLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("mmsBubpLnk", artLinkMap, classOf[Int])
  
  artWmc add createArtIndAjaxLink("artStatusLink", artLinkMap, classOf[Int])
  artWmc add createArtIndAjaxLink("promoLink", artLinkMap, classOf[Int])

  /* To handle ajax links click operation*/
  def createArtIndAjaxLink(id: String, artLinkMap: ListMap[String, AjaxLink[String] with java.io.Serializable], classType: Class[_]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxSortLink[String](id, classType) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        /* Clear and append the existing ms list to temp list*/
        tempArtLiBuf.clear(); tempArtLiBuf.appendAll(artList)
        artList.clear
        var sortingAlg = this.getId() match {
          case ("sgNoLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.sgNr < a2.sgNr
          case ("sgNoLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.sgNr > a2.sgNr
    
          case ("merchGrp") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) == 0 ) if (a1.avg.compareTo(a2.avg)<0) true else false
           else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) < 0) true
           else  false
         
          case ("merchGrp") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) =>
            if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) == 0 ) if (a1.avg.compareTo(a2.avg)>0) true else false
           else if (UFMUtils.getMerchGrpBasedOnCOMSOrderNum(a1.merchGrp,a2.merchGrp,ms.comsOrdNUm) > 0) true
           else false
        
          case ("artNoLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.art < a2.art
          case ("artNoLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.art > a2.art

          case ("varNoLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.variant < a2.variant
          case ("varNoLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.variant > a2.variant

          case ("gebiNoLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.gebi < a2.gebi
          case ("gebiNoLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.gebi > a2.gebi

          case ("descLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => {
            if (a1.desc == null) true else if (a2.desc == null) false else a1.desc < a2.desc
          }
          case ("descLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => {
            if (a1.desc == null) false else if (a2.desc == null) true else a1.desc > a2.desc
          }
          case ("sortTextLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => {
            if (a1.sortText == null) true else if (a2.sortText == null) false else a1.sortText < a2.sortText
          }
          case ("sortTextLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => {
            if (a1.sortText == null) false else if (a2.sortText == null) true else a1.sortText > a2.sortText
          }
          case ("sizeTextLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else a1.sizeText < a2.sizeText
          }
          case ("sizeTextLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else a1.sizeText > a2.sizeText
          }

          case ("cbbLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.cbb < a2.cbb
          case ("cbbLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.cbb > a2.cbb
         
          case ("ptLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.pt < a2.pt
          case ("ptLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.pt > a2.pt
         
         
          case ("promoLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.promo < a2.promo
          case ("promoLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.promo > a2.promo

          case ("subSysNoLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.subSys < a2.subSys
          case ("subSysNoLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.subSys > a2.subSys
       
          case ("supNoLnk") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.suppNo < a2.suppNo
          case ("supNoLnk") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.suppNo > a2.suppNo
                            
          case ("newOrdNoLnk") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.newOrdNr < a2.newOrdNr
          case ("newOrdNoLnk") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.newOrdNr > a2.newOrdNr

          case ("phyQtyLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.phyQty < a2.phyQty
          case ("phyQtyLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.phyQty > a2.phyQty

          case ("assQtyLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.distQty < a2.distQty
          case ("assQtyLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.distQty > a2.distQty

          case ("remQtyLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.remQty < a2.remQty
          case ("remQtyLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.remQty > a2.remQty

          case ("ordQtyLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.ordQty < a2.ordQty
          case ("ordQtyLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.ordQty > a2.ordQty

          case ("priceLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.price < a2.price
          case ("priceLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.price > a2.price

          case ("moqLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.moq < a2.moq
          case ("moqLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.moq > a2.moq

          case ("mmsBubpLnk") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.mmsBubp < a2.mmsBubp
          case ("mmsBubpLnk") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => a1.mmsBubp > a2.mmsBubp
          
          case ("artStatusLink") if ascendingSort => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => if (a1.artStatus == null) true else if (a2.artStatus == null) false else a1.artStatus < a2.artStatus
          case ("artStatusLink") => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => if (a1.artStatus == null) false else if (a2.artStatus == null) true else a1.artStatus > a2.artStatus
          case _ => (a1: OMSOArticleEntity, a2: OMSOArticleEntity) => true
        } //end of match

        ascendingSort = !ascendingSort
        artList.appendAll(tempArtLiBuf.sortWith(sortingAlg))
        target.add(artWmc)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    result.setOutputMarkupId(true)
    artLinkMap += (id -> result)
    result
  } //end of createArtIndAjaxLink

  /* Data provider for the table */
  var artLdp = new ListDataProvider[OMSOArticleEntity](artList)
  /* Data view for the table */

  var artDataView = prepareArtDataView(artLdp)
  artWmc.add(artDataView)

  artWmc.add(new TableClickSelectionBehavior("#arttable"))
  artWmc.add(new TableHighlightBehavior("#arttable"))

  /* To handle the page navigation for the table */
  var artPager = new MSPagingNavigatorWithSizeControl("artPager", artDataView, null, true, null, null, null,"OMSOPanel")
  artWmc.add(artPager)

  val ajaxCBFunct = (target: AjaxRequestTarget) => { } //ms.btnPanel.setSaveStatus(true, target) 

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  def prepareArtDataView(artLdp: ListDataProvider[OMSOArticleEntity]): DataView[OMSOArticleEntity] = {
    var artDataView = new DataView[OMSOArticleEntity]("artTable", artLdp) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[OMSOArticleEntity]) {
        /* Reassign the page size, if user changes the page size*/
        var isPageChanged = false
        var itemsPerPage = getItemsPerPage
        if (pageSize != itemsPerPage) {
          isPageChanged = true
          pageSize = itemsPerPage.toInt
        } //end of page size change check.
        val artEnty = item.getModelObject()
        
                def doAddSupFunc = (target: AjaxRequestTarget) => {

       callModalPanelArt(target, artEnty)

      }



        val rowWmc = new RowWMC("rowWmc", item)
        item add rowWmc

        log.debug("CB Status:" + ( ms.isValiduser && (artEnty.artStatus != STATUS_DEL && artEnty.artStatus != STATUS_PRE_DEL 
                   && artEnty.artStatus != STATUS_CLO && artEnty.changeType != StateChangeType.CLOSE)))
        
        val cbSelect = MSAjaxCheckBox("artSelect", VarModel(artEnty.isSelected, artEnty.isSelected_=), ajaxCBFunct, rowWmc) (MSCompSettings(() => true, 
               () => ( ms.isValiduser && (artEnty.artStatus != STATUS_DEL && artEnty.artStatus != STATUS_PRE_DEL 
                   && artEnty.artStatus != STATUS_CLO && artEnty.artStatus != STATUS_WWS &&artEnty.changeType != StateChangeType.CLOSE))))
        
        rowWmc.add(getMSLabel("sgNo", VarModel(if(artEnty.sgNr==0)"" else artEnty.sgNr ), artEnty).setVisible(artLinkMap.get("sgNoLink").get.isVisible))               
        rowWmc.add(getMSLabel("merchGrp", VarModel(artEnty.merchGrp), artEnty).setVisible(artLinkMap.get("merchGrp").get.isVisible))               
       
        rowWmc.add(getMSLabel("artNo", VarModel(artEnty.art), artEnty).setVisible(artLinkMap.get("artNoLink").get.isVisible))
        
        rowWmc.add(getMSLabel("variantNo", VarModel(artEnty.variant), artEnty).setVisible(artLinkMap.get("varNoLink").get.isVisible))
        rowWmc.add(getMSLabel("gebiNo", VarModel(artEnty.gebi), artEnty).setVisible(artLinkMap.get("gebiNoLink").get.isVisible))
        rowWmc.add(getMSLabel("desc", VarModel(artEnty.desc), artEnty).setVisible(artLinkMap.get("descLink").get.isVisible))
        if(RootApp.sortFullTextCheck(ms.getFilterEntity().get.puar)!= null){
          var str=""
          val sortText = if (artEnty.fullsortText != null) artEnty.fullsortText else ""
          if(sortText.length>=60){
          str=sortText.substring(0,29)+"\n"+" "+sortText.substring(29,60)
       }
       else if(sortText.length<60 && sortText.length>29){
          str=sortText.substring(0,29)+"\n"+" "+sortText.substring(29,sortText.length)
       }
       else{ str=sortText}
        rowWmc.add(getMSLabel("sortText", VarModel(str), artEnty).setVisible(artLinkMap.get("sortTextLink").get.isVisible)).add(new AttributeModifier("title", sortText))
        sizetext.setVisible(false)
        var sizeTextMSCSettings = MSCompSettings(()=>false)
        rowWmc add(MSLabel("sizeText",VarModel(artEnty.sizeText))(sizeTextMSCSettings))
        }
        else{
        rowWmc.add(getMSLabel("sortText", VarModel(artEnty.sortText), artEnty).setVisible(artLinkMap.get("sortTextLink").get.isVisible))
        rowWmc.add(getMSLabel("sizeText", VarModel(artEnty.sizeText), artEnty).setVisible(artLinkMap.get("sizeTextLink").get.isVisible))
        }
        rowWmc.add(getMSLabel("cbb", VarModel(artEnty.cbb), artEnty).setVisible(artLinkMap.get("cbbLink").get.isVisible))
        rowWmc.add(getMSLabel("pt", VarModel(artEnty.pt), artEnty).setVisible(artLinkMap.get("ptLink").get.isVisible))

        rowWmc.add(getMSLabel("subSysNo", VarModel(if(artEnty.subSys==0)"" else artEnty.subSys), artEnty).setVisible(artLinkMap.get("subSysNoLink").get.isVisible))
             
        var supNo = if (artEnty.suppNo == 0) "" else artEnty.suppNo.toString()
        rowWmc add (MSLabel("suppNo", VarModel(supNo)).setVisible(artLinkMap.get("supNoLnk").get.isVisible))
        
        var newOrdNo = if (artEnty.newOrdNr == 0) "" else artEnty.newOrdNr.toString()
        rowWmc add (MSLabel("newOrdNo", VarModel(newOrdNo)).setVisible(artLinkMap.get("newOrdNoLnk").get.isVisible))
        
        // ufm -531   supplier Exchange for OMSO
        val addSupDisable = MSAjaxLink("addSupDisable", doDisableFunc, doErrorFunc, rowWmc)(MSCompSettings(() => !(!artEnty.artStatus.equalsIgnoreCase(STATUS_DEL)&& !artEnty.artStatus.equalsIgnoreCase(STATUS_GRE) && !artEnty.artStatus.equalsIgnoreCase("NULL")&& !artEnty.artStatus.isEmpty() && !artEnty.artStatus.equalsIgnoreCase(STATUS_CLO) && !artEnty.artStatus.equalsIgnoreCase(STATUS_NOTIFY) && !artEnty.artStatus.equalsIgnoreCase(STATUS_NOTIFY_ADD)&& !artEnty.artStatus.equalsIgnoreCase(STATUS_NOTIFY_DEL)&& !artEnty.artStatus.equalsIgnoreCase(STATUS_WWS) && !DateUtil.isPastDate(selectedOrd.delDay) &&(artEnty.newOrdNr==0) ), () => false))
        val addSup = MSAjaxLink("addSup", doAddSupFunc, doErrorFunc, rowWmc)(MSCompSettings(() => (!artEnty.artStatus.equalsIgnoreCase(STATUS_DEL) && !artEnty.artStatus.equalsIgnoreCase(STATUS_WWS) && !artEnty.artStatus.equalsIgnoreCase(STATUS_CLO) && !artEnty.artStatus.isEmpty() && !artEnty.artStatus.equalsIgnoreCase(STATUS_NOTIFY)&& !artEnty.artStatus.equalsIgnoreCase(STATUS_NOTIFY_ADD) && !artEnty.artStatus.equalsIgnoreCase(STATUS_NOTIFY_DEL) && !artEnty.artStatus.equalsIgnoreCase(STATUS_GRE) && !DateUtil.isPastDate(selectedOrd.delDay) &&(artEnty.newOrdNr==0) ), () => true))
    
        rowWmc.add(getMSLabel("phyQty", VarModel(if (!(artEnty.phyQty.isNaN())) artEnty.phyQty else null), artEnty).setVisible(artLinkMap.get("phyQtyLink").get.isVisible))
        rowWmc.add(getMSLabel("assQty", VarModel(artEnty.distQty), artEnty).setVisible(artLinkMap.get("assQtyLink").get.isVisible))
        rowWmc.add(getMSLabel("remQty", VarModel(artEnty.remQty), artEnty).setVisible(artLinkMap.get("remQtyLink").get.isVisible))
        rowWmc.add(getMSLabel("promo", VarModel(artEnty.promo), artEnty).setVisible(artLinkMap.get("promoLink").get.isVisible))

        var orQtyMSCSettings = MSCompSettings(() => true, () => {
            ((artEnty.getChangeType ==  StateChangeType.ADD || artEnty.artStatus ==  STATUS_ADD) || 
        	        	((artEnty.delDate.compareTo(new Date())>=0 || (DateUtil.isSameDay(new Date(), artEnty.delDate) && !STATUS_GRE.equals(artEnty.artStatus)) )&& canEditPriceOrdQty && (artEnty.artStatus != STATUS_CLO && artEnty.artStatus != STATUS_PRE_DEL && artEnty.artStatus != STATUS_WWS && artEnty.artStatus != STATUS_DEL && ( ms.getFilterEntity().get.isNotifiedOrders ||(!ms.getFilterEntity().get.isNotifiedOrders && !artEnty.artStatus.equalsIgnoreCase(""))) && !artEnty.isGRExists)))&&((artEnty.suppNo==0)&&(artEnty.newOrdNr==0))
          }
        )
        
        var priMSCSettings = MSCompSettings(() => true, () => {
             ((artEnty.getChangeType ==  StateChangeType.ADD || artEnty.artStatus ==  STATUS_ADD) ||
             ((artEnty.delDate.compareTo(new Date())>=0 || (DateUtil.isSameDay(new Date(), artEnty.delDate) && !STATUS_GRE.equals(artEnty.artStatus)) ) && canEditPriceOrdQty && (artEnty.artStatus != STATUS_CLO && artEnty.artStatus != STATUS_PRE_DEL && artEnty.artStatus != STATUS_WWS && artEnty.artStatus != STATUS_DEL && ( ms.getFilterEntity().get.isNotifiedOrders ||(!ms.getFilterEntity().get.isNotifiedOrders && !artEnty.artStatus.equalsIgnoreCase(""))) && !artEnty.isGRExists)))&&((artEnty.suppNo==0)&&(artEnty.newOrdNr==0))
            }
        )
        if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEnty.kgPiece==1)&&(artEnty.factor==true)){
          if(artEnty.ordQty>0 && artEnty.moq>0){
          artEnty.ordQtytemp_=(artEnty.ordQty/artEnty.moq)
          }
          else artEnty.ordQtytemp_=(artEnty.ordQty)
          val ordQtyTxt = textBox("ordQty", VarModel(artEnty.ordQtytemp, artEnty.ordQtytemp_=), 2, orQtyMSCSettings,artEnty,item)
          rowWmc.add(ordQtyTxt.add(
          new AjaxEventBehavior("onfocus") {
            def onEvent(target: AjaxRequestTarget) {
              selectedArt = item.getDefaultModel().getObject().asInstanceOf[OMSOArticleEntity]
            }
          }))
        }
        else{
        val ordQtyTxt = textBox("ordQty", VarModel(artEnty.ordQty, artEnty.ordQty_=), 2, orQtyMSCSettings,artEnty,item)
        rowWmc.add(ordQtyTxt.add(
          new AjaxEventBehavior("onfocus") {
            def onEvent(target: AjaxRequestTarget) {
              selectedArt = item.getDefaultModel().getObject().asInstanceOf[OMSOArticleEntity]
            }
          }))
        }
        
        val priceTxt = textBox("price", VarModel(artEnty.price, artEnty.price_=), 4, priMSCSettings,artEnty,item)
        rowWmc.add(priceTxt.add(
          new AjaxEventBehavior("onfocus") {
            def onEvent(target: AjaxRequestTarget) {
              selectedArt = item.getDefaultModel().getObject().asInstanceOf[OMSOArticleEntity]
            }
          }))

        rowWmc.add(getMSLabel("moq", VarModel(artEnty.moq), artEnty).setVisible(artLinkMap.get("moqLink").get.isVisible))

        var bubp  = getMSFloatLabel("bubp",  VarModel(artEnty.mmsBubp), 4, artEnty)
        rowWmc.add(bubp.setVisible(artLinkMap.get("mmsBubpLnk").get.isVisible))

        
        val cbFactor = MSAjaxCheckBox("factor", VarModel(artEnty.factor, artEnty.factor_=), ajaxCBFunct, rowWmc)(MSCompSettings(() => true, () => false))
        rowWmc.add(getMSLabel("artStatus", VarModel(artEnty.artStatus), artEnty).setVisible(artLinkMap.get("artStatusLink").get.isVisible))
      } //end of populateItem			
    } //end of DataView
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB("OMSOPanel")
if(userPreferedRows!=0)pageSize=userPreferedRows
    artDataView setItemsPerPage (pageSize)
    artDataView
  }//end of creating a DataView.
  
  
  /** To reset the variables while refresh */
  var resetVariableStatus = () => {
    canEditPriceOrdQty = false
  }

  /**
   *  This method creates an ajax enabled input field
   */
  def textBox[T](markupid: String, model: IModel[Float], scale:Int, settings: MSCompSettings, artEnt: OMSOArticleEntity, item: Item[OMSOArticleEntity]): MSRichFloatTextField = {
    //val textField = MSRichGenTextField(markupid, model, cls)(settings);
    val textField =  MSRichFloatTextField(markupid, model, scale)(settings)
    
    /* TabIndex setting for quantity and price fields */
    if(markupid.equals("ordQty"))
      textField.add(new AttributeModifier("tabindex", generateQtyTabIndex() + ""))
    else if(markupid.equals("price"))
      textField.add(new AttributeModifier("tabindex", generatePriceTabIndex() + ""))
//    textField.add(new AttributeModifier("onfocus", "this.select();"))
//    textField.add(new AttributeModifier("onclick", "this.select();")) 
    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        ms.removeMsg(target)
        target.add(textField);
        ms.soBtnPnl.enableSaveStatus_=(true); target.add(ms.soBtnPnl.wmc)
        if (markupid.equals("ordQty")) {
          if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEnt.kgPiece==1)){
            if (artEnt.factor){
              val result=ceil(artEnt.ordQtytemp).toFloat
              artEnt.ordQtytemp_=(result)
              target.add(textField)
              val resultMoq = getOneDicimalFunction(result*artEnt.moq)
              artEnt.ordQty_=(resultMoq)
            }
            else {
            if (artEnt.ordQty > 0 && artEnt.ordQty < artEnt.moq) {
              artEnt.ordQty_=(artEnt.moq)
              target.add(textField)
            }
            }
          }
          else{
          /* implementing moq factor for the entered qty  */
          if (artEnt.factor && artEnt.ordQty > 0) {
            val resultMoq = UFMUtils.getRounded2MOQ(artEnt.ordQty, artEnt.moq, artEnt.factor)
            artEnt.ordQty_=(resultMoq)
            target.add(textField)
          } else {
            if (artEnt.ordQty > 0 && artEnt.ordQty < artEnt.moq) {
              artEnt.ordQty_=(artEnt.moq)
              target.add(textField)
            }
          }
          }
          
         /*  Show msg if given ord qty is less than the org ord qty 
          if(artEnt.distQty > 0 && artEnt.ordQty < artEnt.orgOrdQty) ms.showInfoMsg(ms.getKeyVal("omOrdQtyLessThanOrgOrdQty") + artEnt.orgOrdQty, target) */
          
          /* Show msg if given ord qty is less than the dist qty */
          if(artEnt.distQty > artEnt.ordQty){ ms.soBtnPnl.enableSaveStatus_=(false); target.add(ms.soBtnPnl.wmc)
          ms.showErrorMsg(ms.getKeyVal("omOrdQtyLessThanDistQty") + artEnt.distQty, target) }
        } // end of markupid check
      }
    })
    
    /*if(RootApp.sqsBoxCap(selFLEnty.get.puar.toInt).equalsIgnoreCase("1")&&(artEnt.kgPiece==1)&&(artEnt.factor==true)){
    if (markupid.equals("ordQty")) {
       val qty=artEnt.ordQty
       val result=if(artEnt.moq>0){getOneDicimalFunction(qty/artEnt.moq).toString()} else qty
       textField.setDefaultModelObject(result)
    }
    }*/
    
   //On Tab of last price field it should move to the Next page 
    if (item.getIndex() + 1 == pageSize && markupid.equals("price")) {

      val javaScript =
        " if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          " } "

      textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }    
    
    //QC41922: Row selection and highlighting on Tab through fields    
    val js = "{$('table').find('.selected').removeClass('selected');$(this).parent().parent().addClass('selected');$(this).select(); }" 
    textField.add(new AttributeModifier("onfocus", VarModel(js)))  
    
    textField
  }//end of textField
  
  
/**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], entity: OMSOArticleEntity): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = (
        this.add (
           if(entity.suppNo>0 && entity.newOrdNr>0 ||(wid.equals("moq")&& entity.isFromLocalSupMoq) ){
              getRedBoldAttModifier()
            }else{
          entity.artStatus match {
            case STATUS_PRE_DEL => getRedBoldAttModifier()
            case STATUS_PRE_EXP => getRedBoldAttModifier()
            case STATUS_DEL     => getRedAttModifier()
            case STATUS_ADD     => getGreenBoldAttModifier() 
            case STATUS_CLO     => getBlueBoldAttModifier()
            case _ => {
              entity.getChangeType match {
                case StateChangeType.ADD    => getGreenBoldAttModifier()  
                case StateChangeType.DELETE => getRedBoldAttModifier()
                case StateChangeType.CLOSE  => getBlueBoldAttModifier()
                case _ => getBlackAttModifier() 
              }
            }
          }  
            }
      ))
    }//end of MSLabel

    msLbl
  } //getMSLabel

  /**
   * Populate the selected order articles in article view.
   */
  override def populateChildRecords(target: AjaxRequestTarget, optOrdEnty: Option[OMSOOrderEntity]) = {
    artList.clear();
    if (optOrdEnty != None) {
      artList.appendAll(optOrdEnty.get.articles.sortBy(_.art));
      
      ms.soBtnPnl.setUpdateDelAddButtons(optOrdEnty.get)
      target.add(ms.soBtnPnl.wmc)
    }
    
    target.add(artWmc)
  } //end of populateChildRecords
  
  /**
   * To add the selected articles to the selected order.
   */
  def addNewArticles(selArtLi: ListBuffer[OMSOArticleEntity]) = {
    if(selArtLi != null && ! selArtLi.isEmpty) {
      val result = ListBuffer[OMSOArticleEntity]()
      result.appendAll(selectedOrd.articles)
      val existAvgLi = result.map(_.avg)
      selArtLi.foreach(ele => {
        existAvgLi.contains(ele.avg) match {
          case true => {
            var omArt = result.filter(_.avg == ele.avg)(0);
            /* If the added article is exists (Only with DEL art Status is possible) 
             * take that entity and set the artStatus to ADD and change type to UPDATE */
            omArt.artStatus_=(STATUS_ADD); omArt.changeType_=(StateChangeType.UPDATE)
            omArt._ordQty_=(ele.ordQty); omArt._price_=(ele.price)
            omArt.merchGrp_=(ele.merchGrp)
          }
          
          case false => result.append(ele)
        }//end of selected art loop
      })
      
      selectedOrd.articles.clear(); selectedOrd.articles.appendAll(result)
    }//end of null check.
  }//end of addNewArticles

  /**
   * To load the initial data
   */
  def loadInitialData() = {
    var filterEnty = ms.getFilterEntity()
    if (ordList.size > 0) artList.appendAll(ordList.head.articles.sortBy(_.art))
  }

  /**
   * To set the given status to the selected articles.
   */
  def setSelArtsStatus(state: StateChangeType.Value): Boolean = {
    var isChanged = false
    
    ordList.foreach(ord => ord.articles.foreach(ele => {
      ele.isSelected match {
        case true => { ele.setChangeType(state); isChanged = true }
        case false => /* Do nothing */
      }
    }))
    
    if(isChanged) {
      state match {
        case StateChangeType.DELETE => ms.soBtnPnl.setButtonStatus(STATUS_PRE_DEL) 
        
        case StateChangeType.CLOSE  => ms.soBtnPnl.setButtonStatus(STATUS_CLO)
      }
      
      resetSelection
    }//end of change check.
    
    isChanged
  }//end of setSelArtsStatus 
  
  /**
   * To reset the selection of articles.
   */
  def resetSelection = ordList.foreach(_.articles.foreach(_.isSelected_=(false)))

  /**
   * To set the blue color font to selected row.
   */
  def getBlueBoldAttModifier(): AttributeModifier = {
    var style = "color:blue;font-weight:bold;"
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
   * To set the red color font to unselected row.
   */
  def getRedBoldAttModifier(): AttributeModifier = {
    var style = "color:red;font-weight:bold;"
    new AttributeModifier("style", new Model[String](style))
  }
  
  /**
   * To set the blue color font to selected row.
   */
  def getGreenBoldAttModifier(): AttributeModifier = {
    var style = "color:green;font-weight:bold;"
    new AttributeModifier("style", new Model[String](style))
  }
  
 
  
  
  /**
   * To check whether the given list of status exists in articles of each order.
   * Returns true if 
   */
  def isStatusExists(statusLi:List[String]): Boolean = {
    var result: Boolean = false
    ordList.foreach(ord => {
      (ord.articles.view.filter(art => statusLi.contains(art.artStatus)).size > 0) match {
        case true => result = true
        case false => /* Nothing to do */
      }
    })

    result
  }//end of isUpdQtyPriceStatusExists
  
   /**
    * Generate Tab Index sequences
    */
  def generatePriceTabIndex(): Int ={
	   priceTabIndex = priceTabIndex+1
	   priceTabIndex 
  }//end generatePriceTabIndex
  
  /**
    * Generate Tab Index sequences
    */
  def generateQtyTabIndex(): Int ={
	   qtyTabIndex = qtyTabIndex+1
	   qtyTabIndex
  }//end of generateQtyTabIndex
  
 /**
   * To get the getMSFloatLabel
   */
  def getMSFloatLabel(wid: String, model: IModel[Float], decPoints: Int, entity: OMSOArticleEntity): MSFloatLabel = {
    var msLbl = new MSFloatLabel(wid, model, decPoints) {
      override def onConfigure() = (
        this.add (
            
            if(entity.suppNo>0 && entity.newOrdNr>0){
              getRedBoldAttModifier()
            }else{
          entity.artStatus match {
            case STATUS_PRE_DEL => getRedBoldAttModifier()
            case STATUS_DEL     => getRedAttModifier()
            case STATUS_ADD     => getGreenBoldAttModifier() 
            case STATUS_CLO     => getBlueBoldAttModifier()
            case _ => {
              entity.getChangeType match {
                case StateChangeType.ADD    => getGreenBoldAttModifier()  
                case StateChangeType.DELETE  => getRedBoldAttModifier()
                case StateChangeType.CLOSE  => getBlueBoldAttModifier()
                case _ => getBlackAttModifier() 
              }
            }
          } 
            }
      ))
    }
    msLbl
  } //getMSLabel     

}//end of class.