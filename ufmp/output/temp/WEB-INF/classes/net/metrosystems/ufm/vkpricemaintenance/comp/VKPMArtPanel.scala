package net.metrosystems.ufm.vkpricemaintenance.comp

import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import net.metrosystems.ufm.vkpricemaintenance.VKPMScreen
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.ajax.AjaxRequestTarget
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.repeater.data.{ ListDataProvider, DataView }
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.ufm.vkpricemaintenance.entity.{ VKPMDCEntity, VKPMArticleEntity }
import org.apache.wicket.markup.repeater.RepeatingView
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.wmc.{ MSWebMarkupContainer, RowWMC }
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.{ TableHighlightBehavior, TableClickSelectionBehavior }
import net.metrosystems.base.web.component.{ MSPagingNavigatorWithSizeControl, MSModalWindow }
import org.apache.wicket.markup.ComponentTag
import oracle.net.aso.c
import scala.util.control.Breaks._
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.textfield.{ MSRichCurrTextField, MSRichFloatTextField }
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.model.Model
import net.metrosystems.base.util.DateUtil
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallWithKeysListener
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.textfield.FloatModel
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.textfield.MSRichDateTextField

class VKPMArtPanel(id: String, var artList: ListBuffer[VKPMArticleEntity], ms: VKPMScreen) extends Panel(id) {

  val pageRef = this
  /* To capture the page number of Article list data view pager */
  var currArtListPage = 1
  /* Size of the page in page navigator for article list data view */
  var pageSize = 10
  
  var cssClass = false
  var tabIndex = 1
  var textFieldIndex=0
  
  var selectedArticle: VKPMArticleEntity = null

  /**main list*/
  var masterList = ListBuffer[VKPMArticleEntity]()
  /** Temp list will be used for sorting */
  //var tempVKPMLiBuf = ListBuffer[VKPMArticleEntity]()
 

  masterList ++= (artList.sortBy(ele => (ele.artNr, ele.varNr, ele.gebiNr, ele.subSysNr)))

  /* Variables which will be used in store panel functionality like, 
   * next and previous store view navigation*/
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1
  var doLaunchStorePanel = false
  var artSelRow = 1

  val vkpmListForm = new Form("vkpmListForm")
  add(vkpmListForm)
  vkpmListForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")

  mainwmc.setOutputMarkupId(true)
  vkpmListForm.add(mainwmc)
  
  doInitialize

  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
     log.debug("called AbstactDefaultBehavior ... ")
      //target.appendJavaScript("$('input[name=next]').click();")
      val currentPage = artListDataView.getCurrentPage()
      val (pageforTab,textIndex) = pageWithDC(currentPage.toInt, artListDataView.getPageCount().toInt)
       if ((pageforTab != 0) && (pageforTab < artListDataView.getPageCount()) && (textIndex != 0)) {
       artListPager.getPageable().setCurrentPage(pageforTab - 1)
       target.appendJavaScript("$('input[name=next]').click();")
       }else artListPager.getPageable().setCurrentPage(currentPage)
    }
  }
  add(abstrBehave)
  
  
  /**
   *  Create a promotional modal window component and add it to the Panel
   */
  var modal = new MSModalWindow("modal")
  modal.setInitialWidth(1000)
  modal.setInitialHeight(1200)
  modal.setMinimalHeight(1200)
  modal.setMinimalWidth(1000)
  vkpmListForm.add(modal)


  /**
   * Create Header List
   * The Header is created by adding AJAX Links to a WebMarkupContainer
   * Additionally we add the IDs of the Links to a ListMap
   * This ListMap is later used during the population of the data to decide if the column shall be visible or not
   * If the Header column is visible then the data column shall also be visible
   * and the other way round.
   */

  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]()

  var isAllSelected = false
  val headCheckBox = MSAjaxCheckBox("headCheckBox", VarModel(isAllSelected, (isAll: Boolean) => 
    {  isAllSelected_=(isAll); 
    masterList.foreach(_.isCheck_=(isAllSelected)) }), (target: AjaxRequestTarget) => {log.debug("headcheck" + isAllSelected); checkBoxEnableButtonPln(target);  target add mainwmc}, mainwmc)
  
  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("salesbundleNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysNumberLink", linkMap)
  mainwmc add createIndicatingAjaxLink("artDesLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varDesLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sucLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("packTypLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("dcNrLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("avbpLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("logcostLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("nnbpLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("weightedratioLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("avnnekLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("marginLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("todaynspLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("currnspLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("nspLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("validToLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true

    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {

      def onClick(target: AjaxRequestTarget) {

        /** Clear and append the existing mainPage list to temp list*/
        artList.clear(); artList.++=(masterList); masterList.clear()

        var dcSortAlg = (a1: VKPMDCEntity, a2: VKPMDCEntity) => true

        if (this.getId().equals("dcNrLnk")) {

          dcSortAlg = this.getId() match {

            case ("dcNrLnk") if ascendingSort => (a1: VKPMDCEntity, a2: VKPMDCEntity) => if (a1.dcnr < a2.dcnr) true else false
            case ("dcNrLnk") => (a1: VKPMDCEntity, a2: VKPMDCEntity) => if (a1.dcnr > a2.dcnr) true else false

            case _ => (a1: VKPMDCEntity, a2: VKPMDCEntity) => true
          } // end of match

          masterList.appendAll({
            artList.foreach { ele =>
              val sortedDcList = ele.dcList.sortWith(dcSortAlg)
              ele.dcList.clear()
              sortedDcList.foreach(entity => ele.dcList += (entity))
            }
            artList
          })

        } /** Sorting shall be done for any of the other columns First clear the current list*/ else {
          
          var sortingAlg = this.getId() match {

            case ("artnoLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.artNr < a2.artNr) true else false
            case ("artnoLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.artNr > a2.artNr) true else false

            case ("varnoLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.varNr < a2.varNr) true else false
            case ("varnoLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.varNr > a2.varNr) true else false

            case ("bundleNoLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.gebiNr < a2.gebiNr) true else false
            case ("bundleNoLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.gebiNr > a2.gebiNr) true else false
            
            case ("salesbundleNoLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.vkGebiNr < a2.vkGebiNr) true else false
            case ("salesbundleNoLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.vkGebiNr > a2.vkGebiNr) true else false

            case ("subsysNumberLink") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.subSysNr < a2.subSysNr) true else false
            case ("subsysNumberLink") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.subSysNr > a2.subSysNr) true else false

            case ("artDesLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.artDesc < a2.artDesc) true else false
            case ("artDesLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.artDesc > a2.artDesc) true else false

            case ("varDesLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.varDesc < a2.varDesc) true else false
            case ("varDesLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.varDesc > a2.varDesc) true else false
            
            case ("sucLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.gebi < a2.gebi) true else false
            case ("sucLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.gebi > a2.gebi) true else false
            
            case ("packTypLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.pt < a2.pt) true else false
            case ("packTypLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.pt > a2.pt) true else false
            
            case ("avbpLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.avbp < a2.avbp) true else false
            case ("avbpLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.avbp > a2.avbp) true else false

            case ("logcostLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.logCost < a2.logCost) true else false
            case ("logcostLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.logCost > a2.logCost) true else false
            
            case ("weightedratioLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.artWeightRatio < a2.artWeightRatio) true else false
            case ("weightedratioLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.artWeightRatio > a2.artWeightRatio) true else false
            
            case ("avnnekLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.artAvNNEK < a2.artAvNNEK) true else false
            case ("avnnekLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.artAvNNEK > a2.artAvNNEK) true else false

            case ("nnbpLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.nnbp < a2.nnbp) true else false
            case ("nnbpLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.nnbp > a2.nnbp) true else false

            case ("marginLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.margin < a2.margin) true else false
            case ("marginLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.margin > a2.margin) true else false
            
            case ("todaynspLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.todayNSP < a2.todayNSP) true else false
            case ("todaynspLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.todayNSP > a2.todayNSP) true else false

            case ("currnspLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.currNSP < a2.currNSP) true else false
            case ("currnspLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.currNSP > a2.currNSP) true else false

            case ("nspLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.nsp < a2.nsp) true else false
            case ("nspLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => if (a1.nsp > a2.nsp) true else false
            
            case ("validToLnk") if ascendingSort => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => a1.validTill.after(a2.validTill)
            case ("validToLnk") => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => a2.validTill.after(a1.validTill)

            case _ => (a1: VKPMArticleEntity, a2: VKPMArticleEntity) => true

          } // end of match
          masterList.appendAll(artList.sortWith(sortingAlg))
        }

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
        target.appendJavaScript("$('input:text:visible:enabled:first').select();")
      

      } // end of onClick()

    } // end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink

  } // end of createIndicatingAjaxLink
  
  
  def showStorePanel(target: AjaxRequestTarget, modal: ModalWindow, vkpmArtEntity: VKPMArticleEntity, vkpmDcEntity: VKPMDCEntity) = {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val modalpanel = new VKPMStorePanel(modal, modal.getContentId, vkpmArtEntity, vkpmDcEntity, ms)
    modal.setContent(modalpanel)
    modal.setTitle("Store Panel")
    modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {mainwmc.setEnabled(true)}
    })
    modal.setAutoSize(true)
    modal.show(target)
  } // end of showStorePanel

  // To create the article list data view 
  var ldv = new ListDataProvider[VKPMArticleEntity](masterList)

  var artListDataView = new DataView[VKPMArticleEntity]("artList", ldv) {

    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())
    tabIndex = masterList.size + 1
    setTextFieldIndex(getCurrentPage().toInt)
    @Override
    def populateItem(item: Item[VKPMArticleEntity]) {
      //Reassign the page size, if user changes the page size 
      
      var isPageChanged = false
       if (getItemsPerPage() != pageSize) {
        tabIndex = masterList.size + 1
        setTextFieldIndex(getCurrentPage().toInt, getItemsPerPage().toInt)
      }
      var itemsPerPage = getItemsPerPage

      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */
      val wmc = new RowWMC("wmc", item,  () => {
        val absoluteIndex = masterList.indexOf(selectedArticle)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      wmc.setOutputMarkupId(true)
      wmc.setOutputMarkupPlaceholderTag(true)
      item add wmc

      val vkpmartEntity = item.getModelObject()

      /**
       * Creating columns for the master record in the article table.
       * dummy columns are necessary, as some columns will have no values in the master record,
       * but it is needed to be able to hide and show the columns.
       */
      MSAjaxCheckBox("checkBox", VarModel(vkpmartEntity.isCheck, vkpmartEntity.isCheck_=), (target: AjaxRequestTarget) => {checkBoxEnableButtonPln(target)}, wmc)
      wmc.add(MSAjaxLink("img_green_circle", (target: AjaxRequestTarget) => (), (target: AjaxRequestTarget) => ())(MSCompSettings(() => (vkpmartEntity.isAllExported), ()=>false)))
      wmc.add(MSAjaxLink("img_yellow_circle", (target: AjaxRequestTarget) => (), (target: AjaxRequestTarget) => ())(MSCompSettings(() => !(vkpmartEntity.isAllExported), ()=>false)))
      wmc.add(new MSLabel("artnr", VarModel(vkpmartEntity.artNr)).setVisible(linkMap.get("artnoLnk").get.isVisible()))
      wmc.add(new MSLabel("varnr", VarModel(vkpmartEntity.varNr)).setVisible(linkMap.get("varnoLnk").get.isVisible))
      wmc.add(new MSLabel("bundleNr", VarModel(vkpmartEntity.gebiNr)).setVisible(linkMap.get("bundleNoLnk").get.isVisible))
      wmc.add(new MSLabel("salesbundleNr", VarModel(vkpmartEntity.vkGebiNr)).setVisible(linkMap.get("salesbundleNoLnk").get.isVisible))
      wmc.add(new MSLabel("subsysNumber", VarModel(vkpmartEntity.subSysNr)).setVisible(linkMap.get("subsysNumberLink").get.isVisible))
      wmc.add(new MSLabel("artDesc", VarModel(if (vkpmartEntity.artDesc == null) {
        vkpmartEntity.artDesc = " "
      } else if (vkpmartEntity.artDesc.size < 29) {
        vkpmartEntity.artDesc
      } else {
        vkpmartEntity.artDesc.substring(0, 29)
      })).setVisible(linkMap.get("artDesLnk").get.isVisible))

      wmc.add(new MSLabel("varDesc", VarModel(if (vkpmartEntity.varDesc == null) {
        vkpmartEntity.varDesc = " "
      } else if (vkpmartEntity.varDesc.size < 29) {
        vkpmartEntity.varDesc
      } else {
        vkpmartEntity.varDesc.substring(0, 29)
      })).setVisible(linkMap.get("varDesLnk").get.isVisible))
      
           
      wmc.add(new MSLabel("suc", VarModel(vkpmartEntity.gebi)).setVisible(linkMap.get("sucLnk").get.isVisible))
      wmc.add(new MSLabel("pt", VarModel(vkpmartEntity.pt)).setVisible(linkMap.get("packTypLnk").get.isVisible))
      wmc.add(new MSLabel("avbpnr", VarModel(vkpmartEntity.avbp)).setVisible(linkMap.get("avbpLnk").get.isVisible))
      wmc.add(new MSLabel("logcostnr", VarModel(vkpmartEntity.logCost)).setVisible(linkMap.get("logcostLnk").get.isVisible))
      wmc.add(new MSLabel("weightedratio", VarModel(vkpmartEntity.artWeightRatio)).setVisible(linkMap.get("weightedratioLnk").get.isVisible))
    
      wmc.add(new MSLabel("avnnek", VarModel(vkpmartEntity.artAvNNEK)).setVisible(linkMap.get("avnnekLnk").get.isVisible))
      wmc.add(new MSLabel("nnbpnr", VarModel(vkpmartEntity.nnbp)).setVisible(linkMap.get("nnbpLnk").get.isVisible))
      var marginSettings = (MSCompSettings(() => linkMap.get("marginLnk").get.isVisible, () => vkpmartEntity.dcList.flatMap(_.storeList).filter(ele => !(ele.status==RootAppConstants.STATUS_EPR || ele.status==RootAppConstants.STATUS_ERR)).size > 0))
      var nspSettings = (MSCompSettings(() => linkMap.get("nspLnk").get.isVisible, () => vkpmartEntity.dcList.flatMap(_.storeList).filter(ele => !(ele.status==RootAppConstants.STATUS_EPR || ele.status==RootAppConstants.STATUS_ERR)).size > 0))
      wmc.add(new MSLabel("todaynsp", VarModel(vkpmartEntity.todayNSP)).setVisible(linkMap.get("todaynspLnk").get.isVisible))

      wmc.add(new MSLabel("currnsp", VarModel(vkpmartEntity.currNSP)).setVisible(linkMap.get("currnspLnk").get.isVisible))
      var artvarnumber=vkpmartEntity.artNr.toString()+vkpmartEntity.varNr.toString()+vkpmartEntity.gebiNr.toString()+vkpmartEntity.vkGebiNr.toString()
      val dcclasses=if(ms.selFLEnty.isDcTreeHide){
        "dc"+artvarnumber+" dontShowDC"
      }else{
        "dc"+artvarnumber+" showDC"
      }
     val dcArrow=if(ms.selFLEnty.isDcTreeHide)"arrow1 arrow-down" else"arrow1 arrow"
      val dcdisply=new MSLabel("dcdisplay",VarModel("")).setVisible(false)
      val dclinkcontainer = new WebMarkupContainer("dcdisplay")
      wmc.add(dclinkcontainer)
      dclinkcontainer.setOutputMarkupId(true)
      dclinkcontainer.setVisible(true)
      dclinkcontainer.setOutputMarkupPlaceholderTag(true)
      dclinkcontainer.add(MSAjaxLink("callforDc",
            (target: AjaxRequestTarget) => {
              target.appendJavaScript("$('table').find('.selected').removeClass('selected');$('.dc"+artvarnumber+"').closest('tr').addClass('selected')")
              //target.appendJavaScript("if ($('.dc"+artvarnumber+"').hasClass('dontShowDC')){$('.dc"+artvarnumber+"').removeClass('dontShowDC').addClass('showDC');$('.dc"+artvarnumber+"').closest('tr').nextAll('tr:even').removeClass('odd').removeClass('even').addClass('even');$('.dc"+artvarnumber+"').closest('tr').nextAll('tr:odd').removeClass('odd').removeClass('even').addClass('odd');$('.dc"+artvarnumber+"').closest('tr').nextAll('tr').addClass('showAllOrders').removeClass('dontShowAllOrders');$('.dc"+artvarnumber+" .arrow1').removeClass('arrow').addClass('arrow-down');}else{$('.dc"+artvarnumber+"').addClass('dontShowDC').removeClass('showDC');$('.dc"+artvarnumber+"').closest('tr').nextAll('tr:even').removeClass('odd').removeClass('even').addClass('even');$('.dc"+artvarnumber+"').closest('tr').nextAll('tr:odd').removeClass('odd').removeClass('even').addClass('odd');$('.dc"+artvarnumber+"').closest('tr').nextAll('tr').addClass('dontShowAllOrders').removeClass('showAllOrders');$('.dc"+artvarnumber+" .arrow1').removeClass('arrow-down').addClass('arrow');}")
              target.appendJavaScript("if ($('.dc"+artvarnumber+"').hasClass('dontShowDC')){"+
                "$('.dc"+artvarnumber+"').removeClass('dontShowDC').addClass('showDC');"+
                "$('.dc"+artvarnumber+"').closest('tr').nextAll('tr:even').removeClass('odd').removeClass('even').addClass('even');"+
                "$('.dc"+artvarnumber+"').closest('tr').nextAll('tr:odd').removeClass('odd').removeClass('even').addClass('odd');"+
                "$('.dc"+artvarnumber+"').closest('tr').nextAll('tr').addClass('showAllOrders').removeClass('dontShowAllOrders');"+
                "$('.dc"+artvarnumber+" .arrow1').removeClass('arrow-down').addClass('arrow');}"+
                "else{$('.dc"+artvarnumber+"').addClass('dontShowDC').removeClass('showDC');"+
                "$('.dc"+artvarnumber+"').closest('tr').nextAll('tr:even').removeClass('odd').removeClass('even').addClass('even');"+
                "$('.dc"+artvarnumber+"').closest('tr').nextAll('tr:odd').removeClass('odd').removeClass('even').addClass('odd');"+
                "$('.dc"+artvarnumber+"').closest('tr').nextAll('tr').addClass('dontShowAllOrders').removeClass('showAllOrders');"+
                "$('.dc"+artvarnumber+" .arrow1').removeClass('arrow').addClass('arrow-down');}")
            } ).add(new MSLabel("DC", VarModel(("DC")))).add(new MSLabel("DCArrow",VarModel("")).add(new AttributeModifier("class",dcArrow))).add(new AttributeModifier("class",dcclasses)))
      
      /* @tobedone row highlight for repeatable view */

      //to generate alternate even odd rows whether it is article row or supplier row
      wmc.add(new AttributeModifier("class", getCssClass(item.getIndex())))
      wmc.add(new AttributeModifier("tabindex", (masterList.indexOf(vkpmartEntity) + 1) + ""))
      var marginnr=textBoxArt("marginnr", VarModel(vkpmartEntity.margin, vkpmartEntity.margin_=), 2, marginSettings, vkpmartEntity, item,  wmc,tabIndex).add(getColorCode(vkpmartEntity.margin))
      vkpmartEntity.artlevelMarginnr_=(marginnr)
      wmc.add(marginnr)
      var nsp= textBoxArt("nsp", VarModel(vkpmartEntity.nsp, vkpmartEntity.nsp_=), 2, nspSettings, vkpmartEntity, item, wmc,tabIndex)
      vkpmartEntity.artlevelNsp_=(nsp)
      wmc.add(nsp)
      val artValidTill = MSRichDateTextField("validTillDatetxt", VarModel(vkpmartEntity.validTill, vkpmartEntity.validTill_=))(MSCompSettings(() => linkMap.get("validToLnk").get.isVisible, () => vkpmartEntity.dcList.flatMap(_.storeList).filter(ele => !(ele.status == RootAppConstants.STATUS_EPR || ele.status == RootAppConstants.STATUS_ERR)).size > 0))
    vkpmartEntity.artlevelValidtill_=(artValidTill)
      wmc.add(artValidTill)
      
     var prevoiusValue4ArtValid = VarModel(artValidTill.getModel.getObject).getPreviousObject
     // val prevoiusValue=artValidTill.getPreviousObject()
      artValidTill.add(new AjaxFormComponentUpdatingBehavior("onchange") {
        override def onUpdate(target: AjaxRequestTarget) {
          
          
          if (vkpmartEntity.validTill.before(new java.util.Date)) {
               vkpmartEntity.validTill_=(prevoiusValue4ArtValid)
            }   
          
          
          vkpmartEntity.dcList.foreach { ele =>
            ele.dcValidTill_=(vkpmartEntity.validTill)
          }
          vkpmartEntity.dcList.foreach { dEle =>
            dEle.storeList.foreach { ele =>
              ele.storeValidTill_=(dEle.dcValidTill)
            }
          }
          ms.buttonPanel.setSaveButtonStatus(true, target)
          ms.buttonPanel.setExportButtonStatus(true, target)
          target.add(vkpmartEntity.artlevelValidtill)
          vkpmartEntity.dcList.foreach { x => target add x.dclevelValidtill }
          
        }
  })

      
     
      val dcRV = new RepeatingView("dcList")
      dcRV.setOutputMarkupId(true)
      dcRV.setOutputMarkupPlaceholderTag(true)
      var dcHide=if(ms.selFLEnty.isDcTreeHide){
        "dontShowAllOrders" 
      }else{
        "showAllOrders"
      }
      vkpmartEntity.dcList.sortWith((a1,a2)=>a1.dcnr<a2.dcnr).foreach { ele => generateDcRows(ele, item, dcRV, wmc,tabIndex,dcHide,"dc"+artvarnumber) }
      
      item add dcRV
      
     /** To capture the selected article in the data view */
      wmc.add(new AjaxEventBehavior("onclick") {
          override def updateAjaxAttributes(attributes: AjaxRequestAttributes) {

          super.updateAjaxAttributes(attributes);
    
          // attributes.getAjaxCallListeners().add(BlockingAjaxCallWithKeysListener());
      }
      def onEvent(target: AjaxRequestTarget) {
          doSelectOperation(item, target)
        }

      })

      wmc.add(new TableClickSelectionBehavior("#pageList"))
      wmc.add(new TableHighlightBehavior("#pageList"))
      
      item add wmc

    } //end of populateItem
  } //end of art list DataView object
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
if(userPreferedRows!=0)pageSize=userPreferedRows
  artListDataView.setItemsPerPage(pageSize)
  //end of createDataView  
  mainwmc.add(artListDataView)

  mainwmc.add(new TableClickSelectionBehavior("#pageList"))
  mainwmc.add(new TableHighlightBehavior("#pageList"))

  def generateDcRows(dcEntity: VKPMDCEntity, item: Item[VKPMArticleEntity], dcRV: RepeatingView, parentRowWmc: RowWMC[_], tbindex: Int,dcHide:String,artvarnumber:String) = {

    val dcList = new RowWMC(dcRV.newChildId(), item)
    dcList.setOutputMarkupId(true)
    dcList.setOutputMarkupPlaceholderTag(true)
    //to generate alternate even odd rows whether it is article row or supplier row
    dcList.add(new AttributeModifier("class", getCssClassForDc()+" "+dcHide))
    dcRV.add(dcList)

    val dcWmc = MSWebMarkupContainer("dcWmc")
    dcWmc.setOutputMarkupId(true)
    dcWmc.setOutputMarkupPlaceholderTag(true)
    val artEntity = item.getModelObject
    dcWmc.add(MSAjaxLink("callStorePanelLink",
      (target: AjaxRequestTarget) => {
       mainwmc.setEnabled(false)
        doLaunchStorePanel = true
        doSelectOperation(item, target)
        if(doLaunchStorePanel){
         doLaunchStorePanel = false 
         showStorePanel(target, modal, artEntity, dcEntity)
        }
      }).add(new MSLabel("dcNr", VarModel(dcEntity.dcnr)).setVisible(linkMap.get("dcNrLnk").get.isVisible())))

    dcWmc.add(new MSLabel("dcavbpnr", VarModel(dcEntity.avbp)).setVisible(linkMap.get("avbpLnk").get.isVisible))
    dcWmc.add(new MSLabel("dclogcostnr", VarModel(dcEntity.logCost)).setVisible(linkMap.get("logcostLnk").get.isVisible))
    dcWmc.add(new MSLabel("dcweightedratio", VarModel(dcEntity.weightedRatio)).setVisible(linkMap.get("weightedratioLnk").get.isVisible))
    /*avnnek = avbp * weightedratio + logcost 
     * avnnek value calculated at database level there just multiplying avbp * weightedraio
     * here we are adding logcost*/
    dcWmc.add(new MSLabel("dcavnnek", VarModel(dcEntity.avnnek + dcEntity.logCost)).setVisible(linkMap.get("avnnekLnk").get.isVisible))
    dcWmc.add(new MSLabel("dcnnbpnr", VarModel(dcEntity.nnbp)).setVisible(linkMap.get("nnbpLnk").get.isVisible))
    var marginSettings = (MSCompSettings(() => linkMap.get("marginLnk").get.isVisible, () => dcEntity.storeList.filter(ele => !(ele.status==RootAppConstants.STATUS_EPR || ele.status==RootAppConstants.STATUS_ERR)).size > 0))
    var nspSettings = MSCompSettings(() => linkMap.get("nspLnk").get.isVisible, () => dcEntity.storeList.filter(ele => !(ele.status==RootAppConstants.STATUS_EPR || ele.status==RootAppConstants.STATUS_ERR)).size > 0)
    val dcmarginnr=textBoxDC("dcmarginnr", VarModel(dcEntity.margin, dcEntity.margin_=), 2, marginSettings, dcEntity, item, dcList, parentRowWmc, tabIndex).add(getColorCode(dcEntity.margin))
    dcEntity.dclevelMarginnr_=(dcmarginnr)
    dcWmc.add(dcmarginnr)
    val dcnsp=textBoxDC("dcnsp", VarModel(dcEntity.nsp, dcEntity.nsp_=), 2, nspSettings, dcEntity, item, dcList, parentRowWmc, tabIndex)
    dcEntity.dclevelNsp_=(dcnsp)
    dcWmc.add(dcnsp)
    dcWmc.add(new MSLabel("dctodaynsp", VarModel(dcEntity.todayNSP)).setVisible(linkMap.get("todaynspLnk").get.isVisible))
    dcWmc.add(new MSLabel("dccurrnsp", VarModel(dcEntity.currNSP)).setVisible(linkMap.get("currnspLnk").get.isVisible))
    val validTill4Dc = MSRichDateTextField("dcvalidTillDatetxt", VarModel(dcEntity.dcValidTill, dcEntity.dcValidTill_=))(MSCompSettings(() => linkMap.get("validToLnk").get.isVisible, () => dcEntity.storeList.filter(ele => !(ele.status == RootAppConstants.STATUS_EPR || ele.status == RootAppConstants.STATUS_ERR)).size > 0))
    dcEntity.dclevelValidtill_=(validTill4Dc)
    dcWmc.add(validTill4Dc)
    dcList.add(dcWmc)
    
    //ufm-468
    var prevoiusValue4DCValid = VarModel(validTill4Dc.getModel.getObject).getPreviousObject
    validTill4Dc.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
          if (dcEntity.dcValidTill.before(new java.util.Date)) {
               dcEntity.dcValidTill_=(prevoiusValue4DCValid)
            }   
        dcEntity.storeList.foreach { ele =>
          ele.storeValidTill_=(dcEntity.dcValidTill)
        }
        val minimumDate = artEntity.dcList.map(_.dcValidTill).min
        artEntity.validTill_=(minimumDate)
        ms.buttonPanel.setSaveButtonStatus(true, target)
        ms.buttonPanel.setExportButtonStatus(true, target)
        target add artEntity.artlevelValidtill
        artEntity.dcList.foreach { x => target add x.dclevelValidtill }
         val selectedArt="dc"+artEntity.artNr.toString()+artEntity.varNr.toString()+artEntity.gebiNr.toString()+artEntity.vkGebiNr.toString()
        target.appendJavaScript("$('."+selectedArt+"').removeClass('dontShowDC').addClass('showDC');$('."+selectedArt+"').closest('tr').nextAll('tr:even').removeClass('odd').removeClass('even').addClass('even');$('."+selectedArt+"').closest('tr').nextAll('tr:odd').removeClass('odd').removeClass('even').addClass('odd');$('."+selectedArt+"').closest('tr').nextAll('tr').addClass('showAllOrders').removeClass('dontShowAllOrders');$('."+selectedArt+" .arrow1').removeClass('arrow').addClass('arrow-down');")
          
    }
  })
  }
  
  
 def doSelectOperation(item: Item[VKPMArticleEntity], target: AjaxRequestTarget)={
   setSelectionData(item)
 }  
  def setSelectionData(item: Item[VKPMArticleEntity]) = {
    selectedArticle = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = masterList.indexOf(selectedArticle)
  }
  
   /** Row selection and highlighting on Tabbing through fields  */
     val js = "{ if ($(':focus').attr('id').indexOf('dcmarginnr')==-1 || $(':focus').attr('id').indexOf('dcmarginnr')==0) {" +
        "var element = $(':focus').parent().parent().parent().parent().children()[0];" +
        "if (!element.classList.contains('selected')){" +
         " $('#pageList > tbody > tr').removeClass('selected');" +
          "element.className = element.className + ' selected';" +
          "$('input:text').focus(function () { $(this).select(); } );" +
         " }" +
         "}" +
         "else if ($(':focus').attr('id').indexOf('dcnsp')==-1 || $(':focus').attr('id').indexOf('dcnsp')==0){" +
          "var element = $(':focus').parent().parent().parent().children()[0];" +
          "if (!element.classList.contains('selected')){" +
            "$('#pageList > tbody > tr').removeClass('selected');" +
            "element.className = element.className + ' selected';" +
            "$('input:text').focus(function () { $(this).select(); } );" +
          "}" +
        "}" +
       "}" 
    
  
  /**
   *  This method creates input text field in article level
   */
  def textBoxArt(markupid: String, model: IModel[Float], scale: Int, settings: MSCompSettings,
                 vkpmEty: VKPMArticleEntity, item: Item[VKPMArticleEntity],  wmc: RowWMC[_],tbindex: Int): MSRichGenTextField[_] = {
    var textField: MSRichGenTextField[_] = null

    if (markupid.equals("marginnr")) {
      textField = MSRichGenTextField(markupid, FloatModel(VarModel(vkpmEty.margin, vkpmEty.margin_=), scale))(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1 
    } else if (markupid.equals("nsp")) {
      textField = MSRichFloatTextField(markupid, VarModel(vkpmEty.nsp, vkpmEty.nsp_=), scale)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1 
    }

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        val artEnty = item.getModelObject()
        markupid match {
          case "marginnr" => {
            artEnty.dcList.foreach(ele => {
              ele.storeList.foreach(stEle => { stEle.margin_=(artEnty.margin); stEle.getNSP })
              ele.margin_=(artEnty.margin); ele.getNSP;
              artEnty.getNSP

            })
            target add vkpmEty.artlevelMarginnr.add(getColorCode(vkpmEty.margin))
            target add vkpmEty.artlevelNsp
            vkpmEty.dcList.foreach { x => target add x.dclevelNsp }
            vkpmEty.dcList.foreach { x => target add x.dclevelMarginnr.add(getColorCode(x.margin)) }
            tabIndex = masterList.size + 1
            target.appendJavaScript("$('#pageList > tbody:nth-of-type(" + ((currArtIndex % pageSize) + 1) + ") > tr').click();")
            target.appendJavaScript("$('input[tabindex=" + (tbindex + 1) + "]').select();")
            ms.buttonPanel.setSaveButtonStatus(true, target)
            ms.buttonPanel.setExportButtonStatus(true, target)
          }
          case "nsp" => {
            artEnty.getMargin; artEnty.dcList.foreach(ele => {
              ele.nsp_=(artEnty.nsp); ele.getMargin
              ele.storeList.foreach(stEle => { stEle.nsp_=(artEnty.nsp); stEle.getMargin })

            })
            
            target add vkpmEty.artlevelMarginnr.add(getColorCode(artEnty.margin))
            target add vkpmEty.artlevelNsp
            vkpmEty.dcList.foreach { x => target add x.dclevelNsp }
            vkpmEty.dcList.foreach { x => target add x.dclevelMarginnr.add(getColorCode(x.margin)) }
            tabIndex = masterList.size + 1
            target.appendJavaScript("$('#pageList > tbody:nth-of-type(" + ((currArtIndex % pageSize) + 1) + ") > tr').click();")
            target.appendJavaScript("$('input[tabindex=" + (tbindex + 1) + "]').select();")
            ms.buttonPanel.setSaveButtonStatus(true,target)
            ms.buttonPanel.setExportButtonStatus(true, target)
          }
          case _ => {}
        }
    
      }
    })
   
    
   
   
    /** Row selection and highlighting on Tabbing through fields  *//*
     val js = "{ if ($(':focus').attr('id').indexOf('marginnr')==-1 || $(':focus').attr('id').indexOf('marginnr')==0) {" +
        "var element = $(':focus').parent().parent().parent().parent().children()[0];" +
        "if (!element.classList.contains('selected')){" +
         " $('#pageList > tbody > tr').removeClass('selected');" +
          "element.className = element.className + ' selected';" +
          "$('input:text').focus(function () { $(this).select(); } );" +
         " }" +
         "}" +
         "else if ($(':focus').attr('id').indexOf('nsp')==-1 || $(':focus').attr('id').indexOf('nsp')==0){" +
          "var element = $(':focus').parent().parent().parent().children()[0];" +
          "if (!element.classList.contains('selected')){" +
            "$('#pageList > tbody > tr').removeClass('selected');" +
            "element.className = element.className + ' selected';" +
            "$('input:text').focus(function () { $(this).select(); } );" +
          "}" +
        "}" +
       "}" */
    
    textField.add(new AttributeModifier("onfocus", VarModel(js))) 
    
    textField

  }

  def textBoxDC(markupid: String, model: IModel[Float], scale: Int, settings: MSCompSettings,
                vkpmDcEnty: VKPMDCEntity, item: Item[VKPMArticleEntity], dcWmc: RowWMC[_], wmc: RowWMC[_],tbindex: Int): MSRichGenTextField[_] = {
    var textField: MSRichGenTextField[_] = null

    if (markupid.equals("dcmarginnr")) {
      textField = MSRichGenTextField(markupid, FloatModel(VarModel(vkpmDcEnty.margin, vkpmDcEnty.margin_=), scale))(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1 
    } else if (markupid.equals("dcnsp")) {
      textField = MSRichFloatTextField(markupid, VarModel(vkpmDcEnty.nsp, vkpmDcEnty.nsp_=), scale)(settings)
      textField.add(new AttributeModifier("tabindex", tabIndex + ""))
      tabIndex += 1
    }

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        val artEnty = item.getModelObject()
        val selectedArt="dc"+artEnty.artNr.toString()+artEnty.varNr.toString()+artEnty.gebiNr.toString()+artEnty.vkGebiNr.toString()
        markupid match {
          case "dcmarginnr" => {
            vkpmDcEnty.getNSP; vkpmDcEnty.storeList.foreach(ele => {
              ele.nsp_=(vkpmDcEnty.nsp); ele.margin_=(vkpmDcEnty.margin)
            })
            artEnty.evaluteArtEntity(isMargenCalReq=true)
          target add artEnty.artlevelMarginnr.add(getColorCode(artEnty.margin))
          target add artEnty.artlevelNsp
          artEnty.dcList.foreach { x => target add x.dclevelNsp }
          artEnty.dcList.foreach { x => target add x.dclevelMarginnr.add(getColorCode(x.margin)) }
          tabIndex = masterList.size + 1
          target.appendJavaScript("$('."+selectedArt+"').removeClass('dontShowDC').addClass('showDC');$('."+selectedArt+"').closest('tr').nextAll('tr:even').removeClass('odd').removeClass('even').addClass('even');$('."+selectedArt+"').closest('tr').nextAll('tr:odd').removeClass('odd').removeClass('even').addClass('odd');$('."+selectedArt+"').closest('tr').nextAll('tr').addClass('showAllOrders').removeClass('dontShowAllOrders');$('."+selectedArt+" .arrow1').removeClass('arrow').addClass('arrow-down');")
          target.appendJavaScript("$('input[tabindex=" + (tbindex + 1) + "]').select();")
          ms.buttonPanel.setSaveButtonStatus(true,target)
          ms.buttonPanel.setExportButtonStatus(true, target)
          }
          case "dcnsp" => {
            val startTime = System.currentTimeMillis()
            log.info("Start The Calculation => " +startTime)
            vkpmDcEnty.getMargin; vkpmDcEnty.storeList.foreach(ele => {
              ele.nsp_=(vkpmDcEnty.nsp); ele.margin_=(vkpmDcEnty.margin)
            })
            artEnty.evaluteArtEntity(isMargenCalReq=true)
           target add artEnty.artlevelNsp
           target add artEnty.artlevelMarginnr.add(getColorCode(artEnty.margin))
          artEnty.dcList.foreach { x => target add x.dclevelMarginnr.add(getColorCode(x.margin)) }
           artEnty.dcList.foreach { x => target add x.dclevelNsp }
           tabIndex = masterList.size + 1
           target.appendJavaScript("$('."+selectedArt+"').removeClass('dontShowDC').addClass('showDC');$('."+selectedArt+"').closest('tr').nextAll('tr:even').removeClass('odd').removeClass('even').addClass('even');$('."+selectedArt+"').closest('tr').nextAll('tr:odd').removeClass('odd').removeClass('even').addClass('odd');$('."+selectedArt+"').closest('tr').nextAll('tr').addClass('showAllOrders').removeClass('dontShowAllOrders');$('."+selectedArt+" .arrow1').removeClass('arrow').addClass('arrow-down');")
           target.appendJavaScript("$('input[tabindex=" + (tbindex + 1) + "]').select();")
           ms.buttonPanel.setSaveButtonStatus(true,target)
           ms.buttonPanel.setExportButtonStatus(true, target)
          }
          case _ => {}
        }
        
      }
      
    })
   
    //laxma if (tabIndex == masterList.size + textFieldIndex + 1) {
     if (item.getIndex() + 1 == pageSize && markupid.equals("dcnsp")) {
      val javaScript =
        " if(event.keyCode == 9){ " +
          abstrBehave.getCallbackScript() +
          " } "
      textField.add(new AttributeModifier("onkeydown", VarModel(javaScript)))
    }
    
    /* *//** Row selection and highlighting on Tabbing through fields  *//*
     val js = "{ if ($(':focus').attr('id').indexOf('dcmarginnr')==-1 || $(':focus').attr('id').indexOf('dcmarginnr')==0) {" +
        "var element = $(':focus').parent().parent().parent().parent().children()[0];" +
        "if (!element.classList.contains('selected')){" +
         " $('#pageList > tbody > tr').removeClass('selected');" +
          "element.className = element.className + ' selected';" +
          "$('input:text').focus(function () { $(this).select(); } );" +
         " }" +
         "}" +
         "else if ($(':focus').attr('id').indexOf('dcnsp')==-1 || $(':focus').attr('id').indexOf('dcnsp')==0){" +
          "var element = $(':focus').parent().parent().parent().children()[0];" +
          "if (!element.classList.contains('selected')){" +
            "$('#pageList > tbody > tr').removeClass('selected');" +
            "element.className = element.className + ' selected';" +
            "$('input:text').focus(function () { $(this).select(); } );" +
          "}" +
        "}" +
       "}" */
    
    textField.add(new AttributeModifier("onfocus", VarModel(js))) 
    
    textField

  }
  
  
   /** This method is used to set button status in button panel based on selection of check boxes */
  def checkBoxEnableButtonPln(target: AjaxRequestTarget) = if(!(masterList.filter(ele => (ele.changeType == StateChangeType.ADD | ele.changeType == StateChangeType.UPDATE)).size > 0)){
    if(masterList.filter(_.isCheck).size > 0) ms.buttonPanel.setResendButtonStatus(true, target) else ms.buttonPanel.setResendButtonStatus(false, target)
    //target add ms.buttonPanel.artWmc
  }
  
  /**
   * To Get Color Code Based On Margin Value 
   */
  def getColorCode(margin:Float) = {
      (margin < 0) match {
      case true => getRedAttModifier
      case _   => getBlackAttModifier
    }
  } //end of getColorCode()

 
  /**
   * To set the black color font.
   */
  def getBlackAttModifier(): AttributeModifier = {
    var style = "color:black;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getBlackAttModifier

  /**
   * To set the red color font.
   */
  def getRedAttModifier(): AttributeModifier = {
    var style="background-color:#FCB9B9; color:Red;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getRedAttModifier

  def getCssClass(index: Int = -1): String = {
    if (index == 0) cssClass_=(false)
    val reqCssClass = (cssClass match {
      case true  => "even vkpmartlist"
      case false => "odd vkpmartlist"
    }).concat((index != -1 && index == artSelRow - 1) match {
      case true  => " selected"
      case false => ""
    })
    cssClass_=(!cssClass)
    reqCssClass
  }
   def getCssClassForDc(index: Int = -1): String = {
    if (index == 0) cssClass_=(false)
    val reqCssClass = (cssClass match {
      case true  => "even vkpmDClist"
      case false => "odd vkpmDClist"
    }).concat((index != -1 && index == artSelRow - 1) match {
      case true  => " selected"
      case false => ""
    })
    cssClass_=(!cssClass)
    reqCssClass
  }

  /**
   * For any initialization operations.
   */
  def doInitialize = {
    try {
      if (masterList.size > 0) {
        if (selectedArticle == null) selectedArticle = masterList.head
        currArtIndex = masterList.indexOf(selectedArticle)
      } //end of size check.

    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:", e)
    }
  } //end of doInitialize

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) =>
      c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>
      {
        /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
    To re render the screen with same columns when user launches the screen next time.   */
        ms.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
        c.setVisible(s)
      },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      super.onAjaxEvent(target)
      //mainwmc.add(artListDataView)
      target add mainwmc
      // First record in the current page is treated as selected parent this is necessary to jump to first Row after changing to a new page
      doInitialize
      
      

      selectedArticle = masterList.isDefinedAt(artListDataView.getCurrentPage().toInt * pageSize) match {
        case true  => masterList.get(artListDataView.getCurrentPage().toInt * pageSize)
        case false => log.error("Could not get the next page article"); null
      }

     tabIndex = masterList.size + 1
     setTextFieldIndex(artListDataView.getCurrentPage().toInt)
     artSelRow = 1
     target add mainwmc
     target.appendJavaScript("$('input:text:visible:enabled:first').select();")
   
    } //end of onAjaxEvent 

  };

  mainwmc.add(artListPager)

  def setTextFieldIndex(currPageNo: Int, modifiedPageSize: Int = pageSize, refArtIndex: Int = masterList.indexOf(selectedArticle)) = {
    val tmpRefArt = refArtIndex == masterList.indexOf(selectedArticle) match {
      case true  => currPageNo * modifiedPageSize
      case false => refArtIndex
    }
    if (masterList.size > 0) {
      val endIndex = (masterList.size >= (currPageNo + 1) * modifiedPageSize) match {
        case true  => (tmpRefArt + modifiedPageSize - 1)
        case false => (masterList.size % modifiedPageSize - 1)
      }

      textFieldIndex = 0
      for (i <- tmpRefArt to endIndex){
        masterList.get(i).dcList.foreach(art => textFieldIndex += 2)
        textFieldIndex += 2
      }

    }
    textFieldIndex 
  }
  
  def pageWithDC(currPg: Int, totalPages: Int) = {
    var currPage = currPg
    var textIndex = 0
    var nxtPage = 0
    breakable {
       while (textIndex == 0) {
          textIndex = 0
        ((currPage + 1) < totalPages) match {
             case true => {
             artListDataView.setCurrentPage(currPage + 1)
            nxtPage = artListDataView.getCurrentPage().toInt
            log.info("nxtPage " + nxtPage)
            val rowCount = artListDataView.getViewSize().toInt
            val artIndex = nxtPage * pageSize.toInt
             for (i <- artIndex until (artIndex + rowCount)){
              masterList.get(i).dcList.foreach(art => textIndex += 2)
              textIndex +=2
             }
            currPage = nxtPage
             }
             case false => break
          }
       }
    }
    (nxtPage, textIndex)
    }

}