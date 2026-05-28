package net.metrosystems.ufm.stockassignment.comp

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap }
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.ajax.markup.html.form.{ AjaxCheckBox, AjaxSubmitLink }
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior }
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen
import net.metrosystems.ufm.stockassignment.entity.{ StockAssignAddArtEntity, StockAssignArtDcStGlue, StockAssignmentArticleGlue }
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.stockassignment.entity.StockAssignArticleEntity
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger
import StockAssignAddArticle.log
import scala.collection.mutable.LinkedHashMap
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import org.apache.wicket.markup.ComponentTag
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink

object StockAssignAddArticle {
	val log = UFMLogger.namedLog(classOf[StockAssignAddArticle].getCanonicalName())	
}

class StockAssignAddArticle(model: ModalWindow, id: String, mainpage: StockAssignmentScreen) extends Panel(id) {

  val articleGlue = new StockAssignmentArticleGlue()
  val artDcStGlue = new StockAssignArtDcStGlue()
  var PAGE_SIZE = 15
   /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainpage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  val form = new Form("form")
  add(form)

  val _masterList: ListBuffer[StockAssignAddArtEntity] = new ListBuffer()

  /* Used in sort operation */
  var tempList = new ListBuffer[StockAssignAddArtEntity]
  val mainWMC = new WebMarkupContainer("mainwmc")
  mainWMC.setOutputMarkupId(true)
  form.add(mainWMC)

  /* QC_21058 fix, Select all articles check box component and function */
  var isAllArtsSelected = false
  MSAjaxCheckBox("selAllArticles", VarModel(isAllArtsSelected,
    (bool: Boolean) => {
      isAllArtsSelected_=(bool);
      _masterList.foreach(art => { art.isSelected_=(isAllArtsSelected) })
    }),
    (target: AjaxRequestTarget) => { target add mainWMC }, mainWMC)(MSCompSettings(() => true, () => true))

  /* Create table header List */
  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();
  mainWMC add createIndicatingAjaxLink("SortGroupLink", linkMap)
  mainWMC add createIndicatingAjaxLink("SortLink", linkMap)
  mainWMC add createIndicatingAjaxLink("SizeLink", linkMap)
  mainWMC add createIndicatingAjaxLink("ArtNumberLink", linkMap)
  mainWMC add createIndicatingAjaxLink("VariantNumberLink", linkMap)
  mainWMC add createIndicatingAjaxLink("DescriptionLink", linkMap)
  mainWMC add createIndicatingAjaxLink("BundleLink", linkMap)
  mainWMC add createIndicatingAjaxLink("SubsysLink", linkMap)
  mainWMC add createIndicatingAjaxLink("ContentBuyingBundleLink", linkMap)
  mainWMC add createIndicatingAjaxLink("PromotionLink", linkMap)
  mainWMC add createIndicatingAjaxLink("InfoLink", linkMap)

  /* To handle ajax links click operation*/
  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    val result = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Append the existing parent list to temp list and clear main list*/
        tempList.clear(); tempList.appendAll(_masterList)
        _masterList.clear();

        var sortingAlg = this.getId() match {
          case ("SortLink") if ascendingSort => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => if (a1.sortText < a2.sortText) true else false
          case ("SortLink") => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => if (a1.sortText > a2.sortText) true else false
          case ("ArtNumberLink") if ascendingSort => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => if (a1.articleNumber < a2.articleNumber) true else false
          case ("ArtNumberLink") => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => if (a1.articleNumber > a2.articleNumber) true else false
          case ("DescriptionLink") if ascendingSort => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.description == null) true else if (a2.description == null) false else if (a1.description < a2.description) true else false
          }
          case ("DescriptionLink") => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.description == null) false else if (a2.description == null) true else if (a1.description > a2.description) true else false
          }
          case ("PromotionLink") if ascendingSort => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.promotion == null) true else if (a2.promotion == null) false else if (a1.promotion < a2.promotion) true else false
          }
          case ("PromotionLink") => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.promotion == null) false else if (a2.promotion == null) true else if (a1.promotion > a2.promotion) true else false
          }
          case ("InfoLink") if ascendingSort => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.info == null) true else if (a2.info == null) false else if (a1.info < a2.info) true else false
          }
          case ("InfoLink") => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.info == null) false else if (a2.info == null) true else if (a1.info > a2.info) true else false
          }
          case ("SortGroupLink") if ascendingSort => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.sortGroup == null) true else if (a2.sortGroup == null) false else if (a1.sortGroup < a2.sortGroup) true else false
          }
          case ("SortGroupLink") => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.sortGroup == null) false else if (a2.sortGroup == null) true else if (a1.sortGroup > a2.sortGroup) true else false
          }
          case ("SizeLink") if ascendingSort => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
          }
          case ("SizeLink") => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
          }

          case ("SubsysLink") if ascendingSort => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.subsys == null) true else if (a2.subsys == null) false else if (a1.subsys < a2.subsys) true else false
          }
          case ("SubsysLink") => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.subsys == null) false else if (a2.subsys == null) true else if (a1.subsys > a2.subsys) true else false
          }

          case ("ContentBuyingBundleLink") if ascendingSort => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.cbb == null) true else if (a2.cbb == null) false else if (a1.cbb < a2.cbb) true else false
          }
          case ("ContentBuyingBundleLink") => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.cbb == null) false else if (a2.cbb == null) true else if (a1.cbb > a2.cbb) true else false
          }
          case ("VariantNumberLink") if ascendingSort => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.variantNumber == null) true else if (a2.variantNumber == null) false else if (a1.variantNumber < a2.variantNumber) true else false
          }
          case ("VariantNumberLink") => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.variantNumber == null) false else if (a2.variantNumber == null) true else if (a1.variantNumber > a2.variantNumber) true else false
          }
          case ("BundleLink") if ascendingSort => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.bundle == null) true else if (a2.bundle == null) false else if (a1.bundle < a2.bundle) true else false
          }
          case ("BundleLink") => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => {
            if (a1.bundle == null) false else if (a2.bundle == null) true else if (a1.bundle > a2.bundle) true else false
          }

          case _ => (a1: StockAssignAddArtEntity, a2: StockAssignAddArtEntity) => true
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(tempList.sortWith(sortingAlg))

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        mainWMC.addOrReplace(addArtDataView)

        /* tell the AJAX request target to render the container anew */
        target.add(mainWMC)
      } //end of onClick
    } //end of MSIndicatingAjaxSortLink
    
      //to set user preferred column in panel 
    mainpage.rootSession.setUserPreferedColInPanel(result,id, this)
    
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  } //end of createIndicatingAjaxLink

  /**
   * To get the DataView object based on the given ListDataProvider
   */
  var addArtDataView = createDataView(new ListDataProvider[StockAssignAddArtEntity](_masterList))
  def createDataView(ldv: ListDataProvider[StockAssignAddArtEntity]): DataView[StockAssignAddArtEntity] = {
    var addArtDataView = new DataView[StockAssignAddArtEntity]("addArtListView", ldv) {
      val serialVersionUID = 1L

      @Override
      def populateItem(item: Item[StockAssignAddArtEntity]) {
        /* This WebMarkupContainer will hold a master record and all of the detail records
         this is necessary if one needs to do something which shall effect a master record 
         and all its detail records e.g. even/odd colorscheme */
        val wmc = new RowWMC("wmc", item)
        item.setOutputMarkupId(true)
        item add wmc

        val sasdEntity = item.getModelObject()
        /* Wicket binding and column binding value object */
        var cbActive = getAjaxCheckBox(wmc, "Select", VarModel(sasdEntity.isSelected, sasdEntity.isSelected_=))

        wmc.add(new MSLabel("SortGroup", VarModel(if(sasdEntity.sortGroup == 0) "" else sasdEntity.sortGroup)).setVisible(linkMap.get("SortGroupLink").get.isVisible))
        wmc.add(new MSLabel("ArticleNumber", VarModel(sasdEntity.articleNumber)).setVisible(linkMap.get("ArtNumberLink").get.isVisible))
        wmc.add(new MSLabel("VariantNumber", VarModel(sasdEntity.variantNumber)).setVisible(linkMap.get("VariantNumberLink").get.isVisible))
        wmc.add(new MSLabel("Bundle", VarModel(sasdEntity.bundle)).setVisible(linkMap.get("BundleLink").get.isVisible))
        wmc.add(new MSLabel("Sort", VarModel(sasdEntity.sortText)).setVisible(linkMap.get("SortLink").get.isVisible))
        wmc.add(new MSLabel("Size", VarModel(sasdEntity.sizeText)).setVisible(linkMap.get("SizeLink").get.isVisible))
        wmc.add(new MSLabel("Description", VarModel(sasdEntity.description)).setVisible(linkMap.get("DescriptionLink").get.isVisible))
        wmc.add(new MSLabel("Subsys", VarModel(sasdEntity.subsys)).setVisible(linkMap.get("SubsysLink").get.isVisible))
        wmc.add(new MSLabel("CBB", VarModel(sasdEntity.cbb)).setVisible(linkMap.get("ContentBuyingBundleLink").get.isVisible))
        wmc.add(new MSLabel("Promotion", VarModel(sasdEntity.promotion)).setVisible(linkMap.get("PromotionLink").get.isVisible))
        wmc.add(new MSLabel("Info", VarModel(sasdEntity.info)).setVisible(linkMap.get("InfoLink").get.isVisible))
      } //end of populateItem
    } //end of DataView
 
if(userPreferedRows!=0)PAGE_SIZE=userPreferedRows
    addArtDataView setItemsPerPage (PAGE_SIZE)
    addArtDataView
  } //end of creating a DataView. 
  mainWMC.add(addArtDataView)
  mainWMC.add(new TableClickSelectionBehavior("#addArtTbl"))
  mainWMC.add(new TableHighlightBehavior("#addArtTbl"))

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", addArtDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) =>  c.asInstanceOf[MSIndicatingAjaxLink[String]].getMarkup().get(2).asInstanceOf[ComponentTag].getAttribute("key"),
    (c: AjaxLink[String]) => c.isVisible(),
    (c: AjaxLink[String], s: Boolean) =>
    {   
   /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time.   */
      mainpage.rootSession.captureAndSetUserPreferenceinMap(c,s,this)
      c.setVisible(s)
    },this.getClass.getSimpleName) {
    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.
    		   First record in the current page is treated as selected parent*/
      //setProperParent(true, target)       
    } //end of onAjaxEvent 
  };
  mainWMC.add(artListPager)
  /**
   * To create the AjaxCheckBox componet, set the visibility and add it to the given container.
   */
  def getAjaxCheckBox[Boolean](container: WebMarkupContainer, wid: String, model: IModel[java.lang.Boolean]): AjaxCheckBox = {
    val cbAjax: AjaxCheckBox = new AjaxCheckBox(wid, model) {
      override protected def onUpdate(target: AjaxRequestTarget) = {
        //println(" Model object" + getModelObject())
      }
    } //end of AjaxCheckBox					
    container.add(cbAjax)
    cbAjax
  } //end of getAjaxCheckBox

  /**
   * Caption, which has to be shown on header part of the dialog
   */
  var caption = new MSLabel("AddArtCaption", VarModel(mainpage.getKeyVal("assortmentList")))
  mainWMC add caption

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      onExecute(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okButton)

  def onExecute = (target: AjaxRequestTarget) => {
    val con = RootApp.datasource.getConnection()
    try {
      /* do onExecute and close the dialog */
      var isSuccess = false
      val selStockAssignArtMap = artDcStGlue.getNewArtDcStList(getSelectedArticles.toList, mainpage.getSelFilterEntity(), con)
      val selNewEntities = ListBuffer[StockAssignArticleEntity]().++=(selStockAssignArtMap.values)
      selNewEntities.toList.foreach(ele => ele.evaluateCalcFields())
      selNewEntities.foreach(artEnty => {
        isSuccess = articleGlue.insertArticle(artEnty, mainpage.getSelFilterEntity(), con)
        isSuccess match {
          case true => log.info("New Article:" + artEnty.avg + ":" + " is ADDED SUCCESSFULLY")
          case _ => log.info("New Article:" + artEnty.avg + ":" + " is  Not ADDED")
        }
      })
      mainpage.addedArtList.clear()
      mainpage.addedArtList.++=(selStockAssignArtMap.keySet)

      //mainpage.addNewArticles(selNewEntities, target)
      isAllArtsSelected = false
      model.close(target)
      _masterList.clear()
      isSuccess match {
        case true => mainpage.doArtDCRefresh(target)
        case _ =>
        /**Nothing done*/
      }
    } catch {
      case th: Throwable => {
        log.error("Add Article operation failed")
      }
      case e: Exception => {
        log.error("Add Article operation failed")
      }
    } finally {
      if (con != null) con.close()
    } //end of try

  }

  /**
   * To respond cancel button
   */
  MSAjaxLink("cancel",
    (target: AjaxRequestTarget)=> { onAbort(target) },
    (target: AjaxRequestTarget)=> { onAbort(target) },
    form ) 

  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    model.close(target)
    _masterList.clear()
  } //end of onAbort

  /** To get the list of selected articles */
  def getSelectedArticles: ListBuffer[StockAssignAddArtEntity] = _masterList.filter(_.isSelected == true)

  /**
   * To get the entity data from the DB
   */
  def getEntityData() = {
    try {
      _masterList.clear()
      var newArtLi = articleGlue.getNewArticles(mainpage.getSelFilterEntity()).sortWith((a, b) => (a.articleNumber < b.articleNumber))
      var existingLi = mainpage.stockAssignArtList._masterList.map(ele => new ArtVarGeb(ele._artNo, ele.varNo, ele.bundleNo))
      _masterList.++=:(newArtLi.filter(ele => !(existingLi.contains(new ArtVarGeb(ele.articleNumber, ele.variantNumber, ele.gebiNumber)))))
    } catch {
      case e: Exception => {
        log.error("Fetching data for new articles is failed:" ,e)
      }
    }
  } //end of getEntityData
}//end of class