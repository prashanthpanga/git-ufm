package net.metrosystems.ufm.stockmovement.comp

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.{ bufferAsJavaList, mapAsJavaMap, mutableMapAsJavaMap }
import scala.collection.mutable.{ HashMap, ListBuffer, ListMap }
import scala.math.BigDecimal.javaBigDecimal2bigDecimal
import org.apache.wicket.Component
import org.apache.wicket.ajax.{ AbstractDefaultAjaxBehavior, AjaxRequestTarget }
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.markup.html.form.AjaxCheckBox
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.head.IHeaderResponse
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.{ Item, RepeatingView }
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.model.{ IModel, Model }
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.image.TrafficLight
import net.metrosystems.base.web.component.label.{ MSCurrencyLabel, MSLabel }
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.stockmovement.StockMovementScreen
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.util.StateChangeType
import scala.math.abs
import net.metrosystems.base.web.RootAppConstants._
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.label.MSFloatLabel
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.ufm.stockmovement.entity.StockMovementArticleEntity
import net.metrosystems.ufm.stockmovement.StockMovementScreen
import scala.collection.mutable.LinkedHashMap
import org.apache.wicket.markup.ComponentTag
import net.metrosystems.ufm.stockmovement.entity.SMStoreComparator

class StockMovementStorePanel(id: String, var masterList: ListBuffer[StockMovementArticleEntity], ms: StockMovementScreen) extends Panel(id) {
  
  

  val _masterList: ListBuffer[StockMovementArticleEntity] = new ListBuffer()
  /** Sort the store entities*/
  sortEntites  
  def sortEntites(){
    _masterList.clear
    _masterList.++=:(masterList.sorted(SMStoreComparator))
  }

  /* callback Wicket from Javascript after the tab Event on last Textfield ...  */
  val abstrBehave = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {
      log.info("called AbstactDefaultBehavior ... ")
      target.appendJavaScript("$('input[name=next]').click();")
    }
  }
  add(abstrBehave)

  /* A form of this page */
  val storeForm = new Form("storeForm")
  var isFromArticle: Boolean = true
  /* Set the article title info, by fetching from asartlist panel, dynamically */
  val articleInfo = MSLabel("articleInfo", VarModel(if(ms.smArtPanel != null)ms.smArtPanel.storeArtTile else ""))

  /*global Index*/
  var globalindex: Int = 0

  var pageSize = 300

  /* Constructor starts here */
  this add storeForm

  articleInfo.setOutputMarkupId(true)
  storeForm add articleInfo

  /* Previous button, to get the related store info and show it to the user */
  val preRecOnClick = (target: AjaxRequestTarget) => {
    log.debug("Show previous article store information")
        var artDCPnl = ms.getSMArtPanel
        var prevArtEnty = artDCPnl.getPreviousArticle()
        if (prevArtEnty != null) {
          artDCPnl.populateChildRecords(target, prevArtEnty,true)
        }
     
  }
  var preRec = MSAjaxLink("prevArtStoreInfo", preRecOnClick, (target: AjaxRequestTarget) => {})
  preRec.setOutputMarkupId(true)
  storeForm.add(preRec)

  /* Next button, to get the related store info and show it to the user */
  val nextRecOnClick = (target: AjaxRequestTarget) => {
    log.debug("Show next article store information")
    var artDCPnl = ms.getSMArtPanel
        var prevArtEnty = artDCPnl.getNextArticle()
        if (prevArtEnty != null) {
          artDCPnl.populateChildRecords(target, prevArtEnty, true)
        }
  }
  var nextRec = MSAjaxLink("nextArtStoreInfo", nextRecOnClick, (target: AjaxRequestTarget) => {})
  nextRec.setOutputMarkupId(true)
  storeForm.add(nextRec)


  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  storeForm.addOrReplace(wmc)

  /* Constructor ends here */
  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
  wmc add createIndicatingAjaxLink("stIdLnk", linkMap)
  wmc add createIndicatingAjaxLink("stNameLnk", linkMap)
  wmc add createIndicatingAjaxLink("ordTypeLnk", linkMap)
  wmc add createIndicatingAjaxLink("ordDayLnk", linkMap)
  wmc add createIndicatingAjaxLink("delDayLnk", linkMap)
  wmc add createIndicatingAjaxLink("wishQtyLnk", linkMap)
  wmc add createIndicatingAjaxLink("orderQuantityLnk", linkMap)
  //wmc add createIndicatingAjaxLink("expStatusLnk", linkMap)
  wmc add createIndicatingAjaxLink("stOrdNrLnk", linkMap)
  wmc add createIndicatingAjaxLink("expMDLSStatusLnk", linkMap)
  wmc add createIndicatingAjaxLink("expStoreStatusLnk", linkMap)
  wmc add createIndicatingAjaxLink("wa_mengeLnk", linkMap)
  wmc add createIndicatingAjaxLink("wa_boxLnk", linkMap)
  wmc add createIndicatingAjaxLink("transTimeLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a  sorting has been done. */
    var ascendingSort = true
    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        /* Clear the master list */
        masterList.clear(); masterList.++=(_masterList.toList);
        _masterList.clear();

        var sortingAlg = this.getId() match {
          /*case ("stIdLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.sid < a2.sid) true else false
          case ("stIdLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.sid > a2.sid) true else false
          case ("stNameLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.storeName < a2.storeName) true else false
          case ("stNameLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.storeName > a2.storeName) true else false
          case ("qtyLnk") if ascendingSort => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.distQty < a2.distQty) true else false
          case ("qtyLnk") => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => if (a1.distQty > a2.distQty) true else false*/

          case _ => (a1: StockMovementArticleEntity, a2: StockMovementArticleEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))
        /* tell the AJAX request target to render the container anew */
        target.add(wmc)
        //target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick

    } //end of MSIndicatingAjaxLink

      //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink,id, this)
   
    msiAjaxLink.setOutputMarkupId(true)

    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink


  /* To create the article list data view */
  var ldv = new ListDataProvider[StockMovementArticleEntity](_masterList)
  var storeDataView = new DataView[StockMovementArticleEntity]("storeList", ldv) {
    val serialVersionUID = 1L
    add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[StockMovementArticleEntity]) {
      /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd color scheme */
      val rowWmc = new RowWMC("wmc2", item)
      item add rowWmc
      add(new setTabFocusOnLoad())
      pageSize = getItemsPerPage().toInt

      val storeEnty = item.getModelObject()

      rowWmc.add(new MSLabel("stId", VarModel(storeEnty.sid)).setVisible(linkMap.get("stIdLnk").get.isVisible))
      rowWmc.add(new MSLabel("stName", VarModel(storeEnty.storeName)).setVisible(linkMap.get("stNameLnk").get.isVisible))
      rowWmc.add(new MSLabel("ordType", VarModel(storeEnty.orderType)).setVisible(linkMap.get("ordTypeLnk").get.isVisible))
      
      rowWmc.add(new MSLabel("ordDay", VarModel(DateUtil.formatDate(storeEnty.ordDay))).setVisible(linkMap.get("ordDayLnk").get.isVisible))
      rowWmc.add(new MSLabel("delDay", VarModel(DateUtil.formatDate(storeEnty.delDay))).setVisible(linkMap.get("delDayLnk").get.isVisible))
      rowWmc.add(new MSFloatLabel("stWishQty", VarModel(storeEnty.stWishQty), 2).setVisible(linkMap.get("wishQtyLnk").get.isVisible))
      rowWmc.add(new MSFloatLabel("stOrdQty", VarModel(storeEnty.stDistQty), 2).setVisible(linkMap.get("orderQuantityLnk").get.isVisible))

      //rowWmc.add(new MSLabel("expStatus", VarModel(storeEnty.distUpdStatus)).setVisible(linkMap.get("expStatusLnk").get.isVisible))
      rowWmc.add(new MSLabel("stOrdNr", VarModel(storeEnty.stOrdNr)).setVisible(linkMap.get("stOrdNrLnk").get.isVisible))
      rowWmc.add(new MSLabel("mdlsExpStatus", VarModel(storeEnty.mdlsExpStatus)).setVisible(linkMap.get("expMDLSStatusLnk").get.isVisible))
      rowWmc.add(new MSLabel("storeExpStatus", VarModel(storeEnty.storeExpStatus)).setVisible(linkMap.get("expStoreStatusLnk").get.isVisible))
      
      rowWmc.add(new MSLabel("wa_menge", VarModel(storeEnty.wa_menge)).setVisible(linkMap.get("wa_mengeLnk").get.isVisible))
      rowWmc.add(new MSLabel("wa_box", VarModel(storeEnty.wa_box)).setVisible(linkMap.get("wa_boxLnk").get.isVisible))
      rowWmc.add(new MSLabel("transTime", VarModel(storeEnty.transTime)).setVisible(linkMap.get("transTimeLnk").get.isVisible))

      rowWmc.add(new TableClickSelectionBehavior("#StoreList"))
      rowWmc.add(new TableHighlightBehavior("#StoreList")) /**/

      item add rowWmc
    } //end of populateItem
  } //end of createDataView 
    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  storeDataView.setItemsPerPage(pageSize)
  wmc.add(storeDataView)
  
  
  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", storeDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => 
       {
       /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
         To re render the screen with same columns when user launches the screen next time.  */
     ms.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
     c.setVisible(s)
    },this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      target add wmc

      // First record in the current page is treated as selected parent
      // this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  };
  wmc.add(artListPager)


  def setStoreData(storeList : ListBuffer[StockMovementArticleEntity]){
    masterList.clear()
    masterList.++=(storeList)
    sortEntites
  }

}//end of StockAssignStorePanel