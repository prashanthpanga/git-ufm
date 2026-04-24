package net.metrosystems.ufm.supplierassignment.comp
import net.metrosystems.ufm.supplierassignment.entity.SuppAssStoreEntity
import net.metrosystems.ufm.supplierassignment.entity.SuppAssDCEntity
import scala.math._
import scala.collection.JavaConversions._
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import scala.collection.mutable.HashMap
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.list.ListView
import org.apache.wicket.markup.html.list.ListItem
import org.apache.wicket.markup.html.basic.Label
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.html.navigation.paging.PagingNavigator
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.form.Button
import org.apache.wicket.markup.html.panel.FeedbackPanel
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.ajax.markup.html.form.AjaxSubmitLink
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.IModel
import org.apache.wicket.ajax.AjaxEventBehavior
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.panel.CSSFeedbackPanel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.supplierassignment.entity.SuppAssSelectedEntity
import net.metrosystems.ufm.supplierassignment.SupplierAssignmentScreen
import net.metrosystems.ufm.supplierassignment.entity.SuppAssArtExEntity
import net.metrosystems.ufm.supplierassignment.entity.SuppAssFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.ArtExchangeFilterEntity
import net.metrosystems.ufm.supplierassignment.entity.SupplierAssignmentGlue
import net.metrosystems.ufm.supplierassignment.entity.SuppAssArticleEntity
import net.metrosystems.base.web.component.textfield.MSRichFloatTextField
import net.metrosystems.base.web.model.CoreModel
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.ufm.supplierassignment.entity.SACUDGlue
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.web.RootApp
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener


class SuppAssArtExResultPanel(id: String, var exArtList: List[SuppAssArtExEntity] //, mainPage: SupplierAssignmentScreen
, mainPage: Option[Any], suppAssFilterEntity: SuppAssFilterEntity) extends Panel(id) {

  var selectedRow: SuppAssArtExEntity = null
  var remWishQtyDCMap: HashMap[Int, Float] = new HashMap()
  var remWishQty = 0f
  val parentScreen = if (mainPage.get.isInstanceOf[SAScreen]) mainPage.get.asInstanceOf[SAScreen] else mainPage.get.asInstanceOf[SupplierAssignmentScreen]
  if (mainPage.get.isInstanceOf[SAScreen]) {
    remWishQty = mainPage.get.asInstanceOf[SAScreen].saArtEx.searchEntity.map(_.wishQty).sum
    mainPage.get.asInstanceOf[SAScreen].saArtEx.searchEntity.get.dcEntities.foreach(dc => {
    remWishQtyDCMap.put(dc.dcno, dc.wishQty)
    })
  } else {
    remWishQty = mainPage.get.asInstanceOf[SupplierAssignmentScreen].searchEntity.map(_.wishQty).sum
    mainPage.get.asInstanceOf[SupplierAssignmentScreen].searchEntity.get.dcEntities.foreach(dc => {
      remWishQtyDCMap.put(dc.dcno, dc.wishQty)
    })
  }

  val session = getSession().asInstanceOf[RootSession]
  var errorBlurCounter = 0
  var errMsg = ""

  var pageSize = 9
  var tabIndex = 10000 //Initialize the starting number
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1

  var processingExchangeActive = false

  val saExArtResultForm = new Form("saExArtResultForm")
  this add (saExArtResultForm)
  saExArtResultForm.setOutputMarkupId(true)

  /* Container of Button Components for Article and Dc Block */
  val btnwmc = new WebMarkupContainer("btnwmc")
  btnwmc.setOutputMarkupId(true)
  btnwmc.setOutputMarkupPlaceholderTag(true)
  saExArtResultForm.add(btnwmc)

  val mainwmc = new WebMarkupContainer("maingroupwmc")
  mainwmc.setOutputMarkupId(true)
  saExArtResultForm.add(mainwmc)

  /**
   * Sorting:
   * Articles with highest available stock (total all DCs of that article!) shall be at the top.
   * But all DC records of that article shall be together.
   * Finally all records in the article Block shall be sorted ascending by DC
   *
   * Example:
   *
   * unsorted result list
   * AVG: 2|1|1 / DC: 29000 / RemStock: 9000.0
   * AVG: 1|1|1 / DC: 29000 / RemStock: 900.0
   * AVG: 2|1|1 / DC: 39001 / RemStock: 3000.0
   * AVG: 1|1|1 / DC: 39000 / RemStock: 70000.0
   * AVG: 2|1|2 / DC: 19000 / RemStock: 4000.0
   * AVG: 2|1|1 / DC: 39000 / RemStock: 7000.0
   * AVG: 2|1|2 / DC: 39001 / RemStock: 3000.0
   * AVG: 1|1|1 / DC: 39001 / RemStock: 300.0
   * AVG: 2|1|2 / DC: 39000 / RemStock: 7000.0
   * AVG: 2|1|1 / DC: 19000 / RemStock: 1000.0
   * AVG: 2|1|2 / DC: 29000 / RemStock: 9000.0
   * AVG: 1|1|1 / DC: 19000 / RemStock: 100.0
   *
   * sorted result list
   * AVG: 1|1|1 / DC: 19000 / RemStock: 100.0    --
   * AVG: 1|1|1 / DC: 29000 / RemStock: 900.0     |Article Block 1 RemStockTotal: 71300
   * AVG: 1|1|1 / DC: 39000 / RemStock: 70000.0   |
   * AVG: 1|1|1 / DC: 39001 / RemStock: 300.0    --
   * AVG: 2|1|2 / DC: 19000 / RemStock: 4000.0   --
   * AVG: 2|1|2 / DC: 29000 / RemStock: 9000.0    |Article Block 2 RemStockTotal: 23000
   * AVG: 2|1|2 / DC: 39000 / RemStock: 7000.0    |
   * AVG: 2|1|2 / DC: 39001 / RemStock: 3000.0   --
   * AVG: 2|1|1 / DC: 19000 / RemStock: 1000.0   --
   * AVG: 2|1|1 / DC: 29000 / RemStock: 9000.0    |Article Block 3 RemStockTotal: 20000
   * AVG: 2|1|1 / DC: 39000 / RemStock: 7000.0    |
   * AVG: 2|1|1 / DC: 39001 / RemStock: 3000.0   --
   */
  def sortingResultBlock(originalResultList: List[SuppAssArtExEntity]): ListBuffer[SuppAssArtExEntity] = {
    def summing(p: List[SuppAssArtExEntity]): Float = {
      var res: Float = 0f
      p.foreach(e => res += e.availableStock)
      res
    }

    // GROUP ARTICLE: grouping via article / variant / bundle number (not here but later in real code!!!)
    val groupedArticles = originalResultList.groupBy(e => ArtVarGeb(e.art_no, e.varnr, e.gebi_nr))
    // SORT FOR REMAINING STOCK: now sort the grouped articles by remaining stock
    val sortedGroupedArticles = groupedArticles.toList.sortWith((a, b) => (summing(a._2) > summing(b._2)))
    // create a new List Buffer
    val sortedGroupedArticlesList: ListBuffer[SuppAssArtExEntity] = new ListBuffer()
    // SORT ARTICLE BLOCK BY DC and create a new List 
    sortedGroupedArticles.foreach(a => a._2.sortBy(art => art.dcEntity.dcNr).foreach(e => sortedGroupedArticlesList.append(e)))
    sortedGroupedArticlesList
  }

  var _masterList: ListBuffer[SuppAssArtExEntity] = new ListBuffer()
  //  _masterList.++=:(exArtList.sortWith((a, b) => (a.availableStock  > b.availableStock)))
  _masterList.++=:(sortingResultBlock(exArtList))

  /* create Header Information */
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();

  mainwmc add createIndicatingAjaxLink("sortgroupLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNumberLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("articleDescriptionLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("dcNrLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("dcMoqLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("avlStockLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("oldestDelDayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("existingStoreQuantityLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("allocatedStoreQuantityLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        exArtList = Nil; exArtList.++=(_masterList.toList);
        _masterList.clear();

        var sortingAlg = this.getId() match {

          case ("sortgroupLnk") if ascendingSort => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.sortGrpNr < a2.sortGrpNr) true else false
          case ("sortgroupLnk") => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.sortGrpNr > a2.sortGrpNr) true else false
          case ("artnoLnk") if ascendingSort => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.art_no < a2.art_no) true else false
          case ("artnoLnk") => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.art_no > a2.art_no) true else false
          case ("varnoLnk") if ascendingSort => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.varnr < a2.varnr) true else false
          case ("varnoLnk") => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.varnr > a2.varnr) true else false
          case ("bundleNumberLnk") if ascendingSort => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.gebi_nr < a2.gebi_nr) true else false
          case ("bundleNumberLnk") => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.gebi_nr > a2.gebi_nr) true else false
          case ("articleDescriptionLnk") if ascendingSort => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.art_bez < a2.art_bez) true else false
          case ("articleDescriptionLnk") => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.art_bez > a2.art_bez) true else false
          case ("dcNrLnk") if ascendingSort => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.dcEntity.dcNr < a2.dcEntity.dcNr) true else false
          case ("dcNrLnk") => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.dcEntity.dcNr > a2.dcEntity.dcNr) true else false
          case ("dcMoqLnk") if ascendingSort => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.dcmoq < a2.dcmoq) true else false
          case ("dcMoqLnk") => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.dcmoq > a2.dcmoq) true else false
          case ("avlStockLnk") if ascendingSort => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.availableStock < a2.availableStock) true else false
          case ("avlStockLnk") => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.availableStock > a2.availableStock) true else false
          case ("existingStoreQuantityLnk") if ascendingSort => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.existingStoreQuantity < a2.existingStoreQuantity) true else false
          case ("existingStoreQuantityLnk") => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.existingStoreQuantity > a2.existingStoreQuantity) true else false
          case ("allocatedStoreQuantityLnk") if ascendingSort => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.allocatedStorewish < a2.allocatedStorewish) true else false
          case ("allocatedStoreQuantityLnk") => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => if (a1.allocatedStorewish > a2.allocatedStorewish) true else false
          case ("oldestDelDayLnk") if ascendingSort => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => {
            if (a1.oldestDelDay == null) false else if (a2.oldestDelDay == null) true else if ((a1.oldestDelDay).before(a2.oldestDelDay)) true else false
          }
          case ("oldestDelDayLnk") => (a1: SuppAssArtExEntity, a2: SuppAssArtExEntity) => {
            if (a1.oldestDelDay == null) true else if (a2.oldestDelDay == null) false else if ((a1.oldestDelDay).after(a2.oldestDelDay)) true else false
          }

        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(exArtList.sortWith(sortingAlg))

        /* tell the AJAX request target to render the container anew */
        target.add(mainwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  var ldv = new ListDataProvider[SuppAssArtExEntity](_masterList)

  //start of ListView
  val listview = new DataView[SuppAssArtExEntity]("listview", ldv, pageSize) {
    val serialVersionUID = 1L

    @Override
    def populateItem(item: Item[SuppAssArtExEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedRow)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
      wmc.setOutputMarkupId(true)
      item add wmc

      val artsearch = item.getModelObject()
      var stgrp:String = null
      
      if(artsearch.sortGrpNr != 0) stgrp = artsearch.sortGrpNr.toString else ""

      wmc add (MSLabel("sortgroup", VarModel(stgrp)).setVisible(linkMap.get("sortgroupLnk").get.isVisible))  
      //wmc add (MSLabel("sortgroup", VarModel(artsearch.sortGrpNr.toString())).setVisible(linkMap.get("sortgroupLnk").get.isVisible))
      wmc add (MSLabel("artno", VarModel(artsearch.art_no.toString())).setVisible(linkMap.get("artnoLnk").get.isVisible))
      wmc add (MSLabel("var-no", VarModel(artsearch.varnr.toString())).setVisible(linkMap.get("varnoLnk").get.isVisible))
      wmc add (MSLabel("bdle", VarModel(artsearch.gebi_nr.toString())).setVisible(linkMap.get("bundleNumberLnk").get.isVisible))
      wmc add (MSLabel("artdesc", VarModel(artsearch.art_bez.toString())).setVisible(linkMap.get("articleDescriptionLnk").get.isVisible))
      wmc.add(new MSLabel("dcNr", VarModel(artsearch.dcEntity.dcNr)).setVisible(linkMap.get("dcNrLnk").get.isVisible))
      wmc.add(new MSLabel("dcMoq", VarModel(artsearch.dcmoq)).setVisible(linkMap.get("dcMoqLnk").get.isVisible))
      wmc.add(new MSCheckBox("dcMoqFactor", VarModel(artsearch.dcMoqFactor, artsearch.dcMoqFactor_=)) {
        MSCompSettings(() => linkMap.get("dcMoqLnk").get.isVisible, () => false)
      }.setVisible(linkMap.get("dcMoqLnk").get.isVisible))
      wmc add (MSLabel("availablestock", VarModel(artsearch.availableStock)).setVisible(linkMap.get("avlStockLnk").get.isVisible))
      wmc add (MSLabel("existingStoreQuantity", VarModel(artsearch.existingStoreQuantity)).setVisible(linkMap.get("existingStoreQuantityLnk").get.isVisible))

      val vModelAssignedStorewish = VarModel(artsearch.allocatedStorewish, artsearch.allocatedStorewish_=(_: Float))
      val txtAssignedStoreQuantity = createTextField("allocatedStoreQuantity", vModelAssignedStorewish, wmc, artsearch)

      val disDelDay: String = if (artsearch.oldestDelDay != null) session.dateFormat.format(artsearch.oldestDelDay) else ""
      wmc.add(new MSLabel("oldestDelDay", VarModel(disDelDay)).setVisible(linkMap.get("oldestDelDayLnk").get.isVisible))
    }
  }
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=getSession().asInstanceOf[RootSession].getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  listview.setItemsPerPage(pageSize)
  mainwmc.add(listview)

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", listview, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      doInitialize
      target add mainwmc
    } //end of onAjaxEvent 
  } //end of pager 
  artListPager.colSelectLnk.setVisibilityAllowed(false)
  mainwmc.add(artListPager)

  def setSelectionData(item: Item[SuppAssArtExEntity]) = {
    selectedRow = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _masterList.indexOf(selectedRow)
  }

  def doInitialize = {
    try {
      tabIndex = 10000
      if (_masterList.size > 0) {
        selectedRow = _masterList.head
        currArtIndex = _masterList.indexOf(selectedRow)
      }
    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:" ,e)
    }
  } //end of doInitialize

  val okSubmitLink = MSAjaxSubmitLink("ok", saExArtResultForm,
    (target: AjaxRequestTarget, form: Form[_]) => {
      if (!processingExchangeActive) {
        processingExchangeActive = true
        log.info("START processing article exchange for supplier assignment...")
        onExecute(target)
        log.info("END processing article exchange for supplier assignment!")
      } else log.info("Submit button pressed before article exchange for supplier assignment process finished! Another exchange is not initiated. Running process has to finish first!")
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.error("ERROR processing article exchange for supplier assignment!")
      processingExchangeActive = false
      target.add(parentScreen.feedbackPanel)
    }) //end of okSubmitLink

  /*
  val cancelSubmitLink = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      if (mainPage.get.isInstanceOf[SAScreen]) {
        mainPage.get.asInstanceOf[SAScreen].saArtEx.onAbortSearch(target)
      } else {
        mainPage.get.asInstanceOf[SupplierAssignmentScreen].onAbortSearch(target)
      }
    },
    (target: AjaxRequestTarget) => {
      target.add(parentScreen.feedbackPanel)
    })
*/

  var cancelSubmitLink = new MSAjaxLink[Boolean]("cancel") {
    override val ajaxSettings = new MSAjaxSettings() {
      var compSet: MSCompSettings = MSCompSettings(() => true, () => true)
      val aclList: ListBuffer[AjaxCallListener] = ListBuffer[AjaxCallListener](BlockingAjaxCallListener())
      val updateAjaxAttrbutesFct: (AjaxRequestAttributes) => AjaxRequestAttributes = (AjaxRequestAttributes) => { new AjaxRequestAttributes() }

    }
    def onClick(target: AjaxRequestTarget) {
      if (mainPage.get.isInstanceOf[SAScreen]) {
        mainPage.get.asInstanceOf[SAScreen].saArtEx.onAbortSearch(target)
      } else {
        mainPage.get.asInstanceOf[SupplierAssignmentScreen].onAbortSearch(target)
      }

    }
    def onError(target: AjaxRequestTarget) {}
  }       
    
    
    
    
    
    
    
  //  val remWish = MSLabel("remWish", VarModel(remWishQty))
  //  remWish.setOutputMarkupId(true)

  val remWishWmc = new WebMarkupContainer("remWishWmc")
  remWishWmc.setOutputMarkupId(true)
  val remWishListView = new ListView("remWishListView", remWishQtyDCMap.toList.sortWith((a, b) => (a._1 < b._1))) {
    def populateItem(item: ListItem[(Int, Float)]) {
      val dcRemWish = item.getModelObject()
      val remWishDc = MSLabel("remWishDc", VarModel(dcRemWish._1.toString))
      remWishDc.setOutputMarkupId(true)
      val remWishQtyDc = MSLabel("remWishQtyDc", VarModel(dcRemWish._2.toString))
      remWishQtyDc.setOutputMarkupId(true)
      item.add(remWishDc)
      item.add(remWishQtyDc)
    }
  }
  remWishWmc.add(remWishListView)

  saExArtResultForm.add(remWishWmc)

  btnwmc.add(okSubmitLink)
  btnwmc.add(cancelSubmitLink)
  //  saExArtResultForm.add(remWish)  

  def onExecute = (target: AjaxRequestTarget) => {
    try {
      // select articles which have assigned a qty > 0
      val liSelArticles = getSelectedArticles.toList
      liSelArticles.foreach(e => log.info("AVG: " + e.avg.toString() + " Qty: " + e.allocatedStorewish))

     if (!liSelArticles.isEmpty) {
        val suppAssGlue = new SupplierAssignmentGlue()
        // check if some articles to which shall be exchanged to have no records in the database. 
        // if so the add Article functionality from Supplier Assignment has to be called implicitly
          val missingArticleList: ListBuffer[ArtResultEntity] = new ListBuffer()
          suppAssGlue.checkForMissingArticlesRecordsInDB(liSelArticles, suppAssFilterEntity).foreach(
          		e => missingArticleList.append(ArtResultEntity(0, e.art_no, "", "", "", e.varnr, e.gebi_nr, 0, 0)))
          missingArticleList.foreach(e => log.info("Missing Article in DB" + e.toString()))
          val selectedFilterEntity = mainPage.get.asInstanceOf[SAScreen].getSelFilterEntity
    	val sacudGlue = new SACUDGlue(selectedFilterEntity)
        sacudGlue.saveNewArtDcStList(missingArticleList.toList, selectedFilterEntity)

        // create a new filter for the articles which have a qty > 0
        val filterEntity = new ArtExchangeFilterEntity(None, None, None, None)
        val artNoList: ListBuffer[Int] = new ListBuffer()
        liSelArticles.foreach(e => artNoList.prepend(e.art_no))
        filterEntity.setArticleNumber(artNoList.toList)

        // then query those articles from DB and get back a list of SuppAssArticleEntity

        val allExchangeArticles = suppAssGlue.loadSuppAssArticle(filterEntity, suppAssFilterEntity)
        // from this list filter out those which have the correct AVG 
        val finalExchangeArticles: ListBuffer[SuppAssArticleEntity] = new ListBuffer()
        liSelArticles.foreach(selectedEntity =>
          allExchangeArticles.filter(e => e.avg == selectedEntity.avg).foreach(filteredEntity => {
            // only add the article if it is not already in the final list
            if (finalExchangeArticles.find(element => filteredEntity.avg == element.avg) == None) finalExchangeArticles.prepend(filteredEntity)
          }))
        log.info("FINAL:")
        finalExchangeArticles.foreach(e => log.info(e.avg.toString()))

        // set the allocated storewish to the exchange articles
        liSelArticles.foreach(resultArticle => {
	        finalExchangeArticles.foreach(exchangeArticle => {
	          exchangeArticle.dcEntities.foreach(dcEntity => {
	              // if A/V/B and DC number is the same then set the quantity which shall be exchanged on DC level
		          if ((resultArticle.avg == exchangeArticle.avg) && (resultArticle.dcEntity.dcNr == dcEntity.dcno)) {
		            dcEntity.exAllocate_=(resultArticle.allocatedStorewish)
		          }
            }) // end of dcEntity
          }) // end of exchangeArticle
        })

        val originalArticle = if (mainPage.get.isInstanceOf[SAScreen]) {
          mainPage.get.asInstanceOf[SAScreen].saArtEx.searchEntity.get
        } else {
          mainPage.get.asInstanceOf[SupplierAssignmentScreen].searchEntity.get
        }
        if (doDistributionToExchangeArticles(finalExchangeArticles, originalArticle, target)) {
          // save changed articles
          saveDistribution(finalExchangeArticles, originalArticle)
        }
      }

      //      val exchangeSAArticles = new ListBuffer().++=(artDcStGlue.getExchangeArtDcStList(liSelArticles, mainPage.getSelFilterEntity()).values)

      //      _masterList.foreach( a => { println("Allocated: ArtNo: " + a.art_no + " var: " + a.varnr + " gebi_nr: " + a.gebi_nr + " allocated:  " + a.allocatedStorewish) })
      parentScreen.removeMsg(target)
    }
    // mainPage.saArtEx.articleExchangeFinished(target)
    if (mainPage.get.isInstanceOf[SAScreen]) {
      mainPage.get.asInstanceOf[SAScreen].saArtEx.articleExchangeFinished(target)
    } else {
      mainPage.get.asInstanceOf[SupplierAssignmentScreen].articleExchangeFinished()
    }
  }

  //  /**
  //   * Add the exchangeable articles  to the main list
  //   */
  //  def onExecute = (target: AjaxRequestTarget) => {
  //    try {
  //      val liSelArticles = getSelectedArticles.toList      
  //      var exchangeSAArticles = new ListBuffer().++=(artDcStGlue.getExchangeArtDcStList(liSelArticles, mainPage.getSelFilterEntity()).values)
  //      
  //      liSelArticles.foreach(selArticle => {
  //        exchangeSAArticles.foreach(saArticle => {
  //          if (selArticle.avg == saArticle.avg) {
  //            saArticle.exAllocate_=(selArticle.allocatedStock)
  //          }
  //        }) // end of saArticle
  //      }) // end of selArticle
  //      
  //      /* prepare exchangeable article list for allocated qty  greater than zero */
  //      val liSAArt = exchangeSAArticles.filter(_.exAllocate > 0)
  //      liSAArt.toList.foreach(ele => ele.evaluateCalcFields())
  //      
  //      mainPage.addExchangeArticles(liSAArt, target)
  //      mainPage.modal.close(target)
  //      /* if any msg exists in the feed back panel ,remove it  */
  //      mainPage.removeMsg(target)
  //      _masterList.clear()
  //    } catch {
  //      case e: Throwable => log.debug("",e)
  //    }
  //  } 
  //  

  /** To get the list of selected articles */
  def getSelectedArticles: ListBuffer[SuppAssArtExEntity] = _masterList.filter(_.allocatedStorewish > 0f)

  /**
   * Input Field of allocated Quantity with consideration of MOQ, MOQFactor
   */
  def createTextField[T](markupid: String, model: VarModel[Float], container: WebMarkupContainer, saeae: SuppAssArtExEntity): MSRichFloatTextField = {
    var textField: MSRichFloatTextField = null

    if (mainPage.get.isInstanceOf[SAScreen]) {
      val wishDCLi = mainPage.get.asInstanceOf[SAScreen].saArtList.selectedArticle.dcList.filter(_.wishQuantity > 0).map(_.dcNo)

      textField = MSRichFloatTextField(markupid, model, container, 2, true) {
        MSCompSettings(() => linkMap.get("allocatedStoreQuantityLnk").get.isVisible, () => (!mainPage.get.asInstanceOf[SAScreen].isHistoryData && wishDCLi.contains(saeae.dcEntity.dcNr)))
      }
    } else {
      textField = MSRichFloatTextField(markupid, model, container, 2, true) {
        MSCompSettings(() => linkMap.get("allocatedStoreQuantityLnk").get.isVisible, () => { true })
      }
    }

    textField.add(new AttributeModifier("tabindex", generateTabIndex() + ""))

    textField.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      def onUpdate(target: AjaxRequestTarget) {
        /** if any msg exists in the feed back panel ,remove it  */
        parentScreen.removeMsg(target)
        val oldValue: Float = model.getPreviousObject
        if (oldValue > 0) {
          remWishQtyDCMap.put(saeae.dcEntity.dcNr, remWishQtyDCMap.getOrElse(saeae.dcEntity.dcNr, 0f) + oldValue)
        }
        val chkWishQtyLimit = remWishQtyDCMap.getOrElse(saeae.dcEntity.dcNr, 0f)
        log.info("OldValue:" + oldValue)
        //        match {
        //          case  m : VarModel[T] with KeepPreviousObject[T]=> m
        //          case _ => textField.oldVal.get.asInstanceOf[Float]
        //        }
        val roundedQty = UFMUtils.getRounded2MOQ(chkWishQtyLimit, saeae.dcmoq, saeae.dcMoqFactor)
        val maxAllowedQty = if (saeae.dcMoqFactor) {
          if (chkWishQtyLimit < roundedQty && roundedQty >= saeae.dcmoq) {
            roundedQty - saeae.dcmoq
          } else if (chkWishQtyLimit < roundedQty && roundedQty < saeae.dcmoq) 0
          else roundedQty
        } else if (roundedQty < saeae.dcmoq) 0f
        else roundedQty

        if (saeae.dcMoqFactor && saeae.allocatedStorewish > 0) {
          /** Quantity higher than MOQ, therefore roundup to next Quantity */
          val resultMoq = UFMUtils.getRounded2MOQ(saeae.allocatedStorewish, saeae.dcmoq, saeae.dcMoqFactor)
          /** check if assigned Qty is higher than StoreWish Qty */
          if (resultMoq > chkWishQtyLimit)
            /**
             * rule: Maximum allowed Quantity Allocation Maximum of Store Wishes plus rounded up quantity of MOQ.
             * SumStoreWish: 100
             * SelArticle Bundle: 10
             * ExArticle Bundle: 15
             * new Assigned Quantity: 105 -> this is limit
             */
            saeae.allocatedStorewish_=(maxAllowedQty)
          else
            saeae.allocatedStorewish_=(resultMoq)

          target.add(textField)
        } else if (saeae.allocatedStorewish > 0 && saeae.allocatedStorewish >= saeae.dcmoq) {

          if (saeae.allocatedStorewish > maxAllowedQty) saeae.allocatedStorewish_=(maxAllowedQty)
          else saeae.allocatedStorewish_=(saeae.allocatedStorewish)
          target.add(textField)
        } else if (saeae.allocatedStorewish > 0) {
          /** allocate at least MOQ */
          if (maxAllowedQty >= saeae.dcmoq) saeae.allocatedStorewish_=(saeae.dcmoq)
          saeae.allocatedStorewish_=(0)
          target.add(textField)
        }

        if (saeae.allocatedStorewish < 0) {
          /**handling negative values */
          saeae.allocatedStorewish_=(0)
          target.add(textField)
        }

        if (saeae.allocatedStorewish > 0) {
          remWishQtyDCMap.put(saeae.dcEntity.dcNr, remWishQtyDCMap.getOrElse(saeae.dcEntity.dcNr, 0f) - saeae.allocatedStorewish)
        }
        /*else {
          remWishQtyDCMap.put(saeae.dcEntity.dcNr, remWishQtyDCMap.getOrElse(saeae.dcEntity.dcNr, 0f) + oldValue) //          remWishQty =  remWishQty + oldValue 
        }*/
        if (remWishQty < 0)
          parentScreen.showError("allocatedQtyExceeds", target)

        //update the model and then refresh the block containing the remaining total wish quantity for the DCs
        remWishListView.setModelObject(remWishQtyDCMap.toList)
        target.add(remWishWmc)
      } // end of onUpdate 

      override def onError(target: AjaxRequestTarget, except: java.lang.RuntimeException) {
        super.onError(target, except)
        target.focusComponent(textField)
        errorBlurCounter = 3
        errMsg = if (textField.getFeedbackMessages() == null) "" else textField.getFeedbackMessages().first().toString
        target.add(parentScreen.feedbackPanel)
      }
    })
    textField
  } //end of createTextField  

  /**
   * Generate Tab Index sequences
   */
  def generateTabIndex(): Int = {
    tabIndex = tabIndex + 1
    tabIndex
  } //end of generateTabIndex

  /**
   * distribution is now done from the original article to the designated exchange articles.
   */
  def doDistributionToExchangeArticles(exArtLb: ListBuffer[SuppAssArticleEntity], originalArticle: SuppAssArticleEntity, target: AjaxRequestTarget): Boolean = {
    var successfulDistribution = false
    var existingStLb: ListBuffer[SuppAssStoreEntity] = new ListBuffer()
    var selDCLb: ListBuffer[SuppAssDCEntity] = new ListBuffer()

    try {
      log.info("  stockAssignArtList.selectedArticle.artNo: " + originalArticle.artNo)
      originalArticle.dcEntities.foreach(ele => log.info("Number of Stores for DC " + ele.dcno + " => " + ele.stEntities.size))
      originalArticle.dcEntities.foreach(ele => ele.stEntities.foreach(stEle => {

        if (stEle.wishQty1 > 0f && ele.wishQty > 0) {
          /*round the percentage  to two decimal places */
          val tmpPerct = (round(((stEle.wishQty1 * 100) / ele.wishQty) * 100) / 100.0).toFloat
          stEle.artDistPerct_=(tmpPerct)
          /*assign parent article wish qty to temp wish qty for push qty for the child articles  */
          stEle.exArtTempWishQty_=(ele.wishQty)
          log.info(" selected article => DC: " + ele.dcno + " store wish Qty: " + stEle.wishQty1 + " store " + stEle.sid + " stEle.artDistPerct:" + stEle.artDistPerct)
        }
      }))

      selDCLb = originalArticle.dcEntities
      if (exArtLb != null && exArtLb.size > 0) {
        /* loop through each exchangeable article to set qty at store level*/
        exArtLb.foreach(exArtEle => {
          // for each article in the exchangeable article list...
          var artLevelAssigQty = 0f
          var blnIsExsts = false
          // check all DCs for the original article...
          selDCLb.foreach(selDCEle => {
            // and check for all DCs of the exchangeable article... 
            exArtEle.dcEntities.foreach(exDCEle => {
              var dcRemQty = exDCEle.remQty
              if ((selDCEle.dcno == exDCEle.dcno) && (exDCEle.exAllocate > 0f)) {
                var dcLevelAssigQty = 0f
                /* distribute for from higher percentage  */
                selDCEle.stEntities.sortBy(_.artDistPerct).reverse.foreach(selStEle => {

                  exDCEle.stEntities.foreach(exchangeStEle => {

                    /*compare selected article store sid and wishQty greater than zero with the exchangeable articles */
                    if (selStEle.exArtTempWishQty > 0 && selStEle.sid == exchangeStEle.sid) {
                      exArtEle.setChangeType(StateChangeType.UPDATE)

                      /* calculate the store with qty for the exchangeble article based on the wish percentage of original/selected article to be replaced */
                      var tmpWishQty = calExArtStoreQty(selStEle.artDistPerct, exDCEle.exAllocate, exDCEle.moq, exDCEle.orderFactor)
                      log.info(" update=> exchangeStEle:" + exchangeStEle.marktBestellArtXdId.toString() + " artNr:" + exArtEle.artNo + "  selStEle.artDistPerct:" + selStEle.artDistPerct + " selStEle.sid: " + selStEle.sid + " dcRemQty:" + dcRemQty + " tmpWishQty: " + tmpWishQty + " exDCEle.moq:" + exDCEle.moq + " exDCEle.orderFactor:" + exDCEle.orderFactor + " exArtEle.exAllocate:" + exArtEle.exAllocate)

                      /* For exchangable Article store level wich qty handling */
                      exchangeStEle.wishQty1_=(exchangeStEle.wishQty1 + tmpWishQty)
                      artLevelAssigQty += tmpWishQty
                      dcLevelAssigQty += tmpWishQty
                      /* selected article wish to be  deducted as it is replaced with  another articl/articles qty */
                      var tmpDiff = if (selStEle.wishQty1 > tmpWishQty) selStEle.wishQty1 - tmpWishQty else 0
                      selStEle.wishQty1_=(tmpDiff)
                      log.info("ID: " + selStEle.marktBestellArtXdId + " Qty Store " + selStEle._sid + " : " + selStEle._wishQty1)
                    } // end of sid Comparison
                  }) // end of exDCEle.stEntities.foreach
	            		    }) // end of selDCEle.stEntities.foreach
                log.info("Store Quantity of " + dcLevelAssigQty + " moved from article / DC " + originalArticle.avg + " / " + selDCEle.dcno + " to article / DC " + exArtEle.avg + " / " + exDCEle.dcno)
                UFMUtils.log2db("ART_EX_SUPP_ASS", "Store Quantity of " + dcLevelAssigQty + " moved from article / DC " + originalArticle.avg + " / " + selDCEle.dcno + " to article / DC " + exArtEle.avg + " / " + exDCEle.dcno)
              } // end of dcno Comparison
            }) // end of exArtEle.dcEntities.foreach
          }) // end of existingDCLb.foreach         

          /*set the article level temporary allocated qty for selected article and existing article to  further use*/
          originalArticle.tmpExAllocate_=(originalArticle.tmpExAllocate + artLevelAssigQty)
          exArtEle.tmpExAllocate_=(artLevelAssigQty)
          log.info("Store Quantity of " + artLevelAssigQty + " moved from article " + originalArticle.avg + " to article " + exArtEle.avg)
          UFMUtils.log2db("ART_EX_SUPP_ASS", "Store Quantity of " + artLevelAssigQty + " moved from article " + originalArticle.avg + " to article " + exArtEle.avg)
        } // end of Remaining stock check  
        )
      }
      successfulDistribution = true
    } catch {
      case e: Exception => {
        log.error("Add article operation is failed, reason:" ,e)
        parentScreen.showErrorMsg(parentScreen.getKeyVal("addExcahngeArticles failed") + ":" + e.getMessage(), target)
      }
    } //end of try

    successfulDistribution
  } //end of addExcahngeArticles

  /*
   * calculate the store with qty for the excahngeble article based on the wish percentage of original/selected article to be replaced   
   */
  def calExArtStoreQty(artDistPerct: Float, allocatedQty: Float, dcMoq: Float, dcMoqFactor: Boolean): Float = {
    var calResult = 0f
    calResult = (allocatedQty * artDistPerct) / 100
    /*
	   * implementing moq factor for the entered Qty 
	   */
    if (dcMoqFactor && calResult > 0) {
      calResult = UFMUtils.getRounded2MOQNew(calResult, dcMoq, dcMoqFactor)
      log.debug(" after moq implement =>  :" + calResult)
    } else if (calResult > 0 && calResult < dcMoq) {
      calResult = dcMoq
      log.debug(" else after moq :" + calResult)
    }
    /*rouding up the result value */
    ceil(calResult).toFloat
  } //calExArtStoreQty

  def saveDistribution(exArtLb: ListBuffer[SuppAssArticleEntity], originalArticle: SuppAssArticleEntity): Boolean = {
    var saveSuccessful = false
    val allArticles = exArtLb
    allArticles.prepend(originalArticle)
    val suppAssGlue = new SupplierAssignmentGlue()
    saveSuccessful = suppAssGlue.saveArticleExchange(allArticles.toList)
    saveSuccessful
  }

}//end of class