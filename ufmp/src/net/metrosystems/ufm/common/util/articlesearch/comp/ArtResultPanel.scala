package net.metrosystems.ufm.common.util.articlesearch.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap }
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.{ MSAjaxLink, MSIndicatingAjaxLink }
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.ufm.common.util.articlesearch.entity.ArtResultEntity
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.component.util.MSCompSettings
import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.base.web.session.RootSession

/**
 * To show the result values (list of ArtResultEntity) in the view.
 */
class ArtResultPanel(id: String, var masterList: List[ArtResultEntity], searhPnl: ArtSearchPanel, mainPage: RootWebpage) extends Panel(id) {

  var selectedRow: ArtResultEntity = null
  var pageSize = 20

  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1
  
  val isForSD = searhPnl.afEntity.isForSD
  val isForRU = searhPnl.afEntity.isForRU
  val isForBBXD = searhPnl.afEntity.isForBBXD

  val articleResultForm = new Form("articleResultForm")
  this add (articleResultForm)
  articleResultForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("maingroupwmc")
  mainwmc.setOutputMarkupId(true)
  articleResultForm.add(mainwmc)

  var _masterList: ListBuffer[ArtResultEntity] = new ListBuffer()
  val omArtFunc = (artResEnty: ArtResultEntity) => {val copy = artResEnty.copy(subSysNo = 0, projArtId = 0, bubp  = 0, tid = -1); copy.ordNo_=(0); copy.cbb_=(artResEnty.cbb); copy}
  var load = isForSD match {
    case false => _masterList.++=:(masterList.sortWith((a, b) => (a.art_no < b.art_no)))
    case _ => _masterList.appendAll(masterList.groupBy(omArtFunc).keys.toList.distinct.sortWith((a, b) => (a.art_no < b.art_no)))
  }
  
  // create Header Information
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  var isAllSelected = false

  MSAjaxCheckBox("headcheck", VarModel(isAllSelected, (bool: Boolean) =>
    {
      isAllSelected_=(bool);
      _masterList.foreach(_.selected_=(isAllSelected))
    }), (target: AjaxRequestTarget) => { log.debug("headcheck" + isAllSelected); target add mainwmc }, mainwmc)

  mainwmc add createIndicatingAjaxLink("sgnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bdleLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artSubsysLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artdescLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sizeTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("cbbLnk", linkMap)

  
  var tempMaster:List[ArtResultEntity] = List()
  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /*  Clear the master list */
        tempMaster = Nil; tempMaster.++=(_masterList.toList);
        _masterList.clear();

        /* prepend the newly added articles to the existing master list 
         Sorting shall be done for any of the other columns 
           First clear the current list */
        _masterList.clear();

        var sortingAlg = this.getId() match {
          case ("sgnoLnk") if ascendingSort => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.sg_no < a2.sg_no)
          case ("sgnoLnk") => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.sg_no > a2.sg_no)

          case ("artnoLnk") if ascendingSort => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.art_no < a2.art_no)
          case ("artnoLnk") => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.art_no > a2.art_no)
          case ("varLnk") if ascendingSort => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.sorten_text < a2.sorten_text)
          case ("varLnk") => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.sorten_text > a2.sorten_text)
          case ("bdleLnk") if ascendingSort => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.gebi_nr < a2.gebi_nr)
          case ("bdleLnk") => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.gebi_nr > a2.gebi_nr)
          case ("artSubsysLnk") if ascendingSort => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.subSysNo < a2.subSysNo)
          case ("artSubsysLnk") => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.subSysNo > a2.subSysNo)
          case ("artdescLnk") if ascendingSort => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.art_bez < a2.art_bez)
          case ("artdescLnk") => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.art_bez > a2.art_bez)
          case ("sortTextLnk") if ascendingSort => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.sorten_text < a2.sorten_text)
          case ("sortTextLnk") => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.sorten_text > a2.sorten_text)
          case ("sizeTextLnk") if ascendingSort => (a1: ArtResultEntity, a2: ArtResultEntity) => ((a1.size_text == null) || ((a2.size_text != null) && (a1.size_text < a2.size_text)))
          case ("sizeTextLnk") => (a1: ArtResultEntity, a2: ArtResultEntity) => !((a1.size_text == null) || ((a2.size_text != null) && (a1.size_text < a2.size_text)))
          case ("cbbLnk") if ascendingSort => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.cbb < a2.cbb)
          case ("cbbLnk") => (a1: ArtResultEntity, a2: ArtResultEntity) => (a1.cbb > a2.cbb)
        } //end of match

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        _masterList.appendAll(tempMaster.sortWith(sortingAlg))

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  var ldv = new ListDataProvider[ArtResultEntity](_masterList)
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=getSession().asInstanceOf[RootSession].getUserPreferedRowsInDB(this.getClass.getSimpleName)
if(userPreferedRows!=0)pageSize=userPreferedRows
  //start of ListView
  val listview = new DataView[ArtResultEntity]("listview", ldv, pageSize) {
    val serialVersionUID = 1L
    @Override
    def populateItem(item: Item[ArtResultEntity]) {

      /* This WebMarkupContainer will hold a master record and all of the detail records
	         this is necessary if one needs to do something which shall effect a master record 
	         and all its detail records e.g. even/odd colorscheme */
      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedRow)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })

      wmc.setOutputMarkupId(true)
      item add wmc

      val artsearch = item.getModelObject()
      MSAjaxCheckBox("check", VarModel(artsearch.selected, artsearch.selected_=), (target: AjaxRequestTarget) => {
        log.debug("check")
        setSelectedObject(artsearch)
        selectedRow.setChangeType(StateChangeType.ADD)
      }, wmc)
      //wmc add (MSLabel("sgno", VarModel(artsearch.sg_no.toString())).setVisible(linkMap.get("sgnoLnk").get.isVisible))
      wmc add (MSLabel("sgno", VarModel(artsearch.disSgNo)).setVisible(linkMap.get("sgnoLnk").get.isVisible))
      wmc add(MSLabel("artno", VarModel(artsearch.art_no.toString())).setVisible(linkMap.get("artnoLnk").get.isVisible))
      wmc add (MSLabel("var", VarModel(artsearch.varnr)).setVisible(linkMap.get("varLnk").get.isVisible))
      wmc add (MSLabel("bdle", VarModel(artsearch.gebi_nr.toString())).setVisible(linkMap.get("bdleLnk").get.isVisible))
      wmc add (MSLabel("subsys", VarModel(if(artsearch.subSysNo==0)"" else artsearch.subSysNo)).setVisible(linkMap.get("artSubsysLnk").get.isVisible))
      wmc add (MSLabel("artdesc", VarModel(artsearch.art_bez)).setVisible(linkMap.get("artdescLnk").get.isVisible))
      wmc add (MSLabel("sort", VarModel(artsearch.sorten_text)).setVisible(linkMap.get("sortTextLnk").get.isVisible))
      wmc add (MSLabel("size", VarModel(artsearch.size_text)).setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      wmc add (MSLabel("cbb", VarModel(artsearch.cbb)).setVisible(linkMap.get("cbbLnk").get.isVisible))
    }
  }
  mainwmc.add(listview)
  
  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", listview, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      <!-- MBO201204-->
      doInitialize
      target add mainwmc

    } //end of onAjaxEvent 
  };
  artListPager.colSelectLnk.setVisibilityAllowed(false)
  mainwmc.add(artListPager)

  /**
   * To respond on ok click.
   */
//#W6_S  
//  var okSubmitLink = new MSAjaxLink[Boolean]("ok") {
//    def onClick(target: AjaxRequestTarget) {
//      try {
//        val newArtLi = _masterList filter (_.selected.equals(true))
//        var isPageRefreshReq = true
//        if (newArtLi.nonEmpty) {
//          isForSD match {
//            case false => {
//              if(isForRU || isForBBXD) newArtLi.foreach(ele => ele.ordNo_=(searhPnl.getSelOrderNo))
//              mainPage.setSelectedArticle(newArtLi.toList, target)
//              isPageRefreshReq = false
//            }
//            case _ => {
//              val newAvgLi = newArtLi.map(_.avg)
//              val sdNewLi  = masterList.filter(ele => newAvgLi.contains(ele.avg))
//              mainPage.setSelectedArticle(sdNewLi, target)
//            }
//          }
//          _masterList.clear()
//          searhPnl.srchdesc.setDefaultModelObject("")
//          searhPnl.isArticleBlockVisible = false
//          onAbortSearch(target, isPageRefreshReq)
//        } else {
//          mainPage.showError("selectionFailed", target)
//        }
//      } catch {
//        case e: Exception => {
//          mainPage.showError("addArticleFailed", target)
//          log.error("Article insert failed:" ,e)
//        }
//      } //end of try
//    } //end of onClick
//    def onError(target: AjaxRequestTarget) {}
////    override protected def getAjaxCallDecorator() = new BlockUIDecorator(true)
//  } //end of okSubmitLink 
  
  val okSubmitLinkOnClick = (target: AjaxRequestTarget) => {
      try {
        val newArtLi = _masterList filter (_.selected.equals(true))
        var isPageRefreshReq = true
        if (newArtLi.nonEmpty) {
          isForSD match {
            case false => {
              if(isForRU || isForBBXD) newArtLi.foreach(ele => ele.ordNo_=(searhPnl.getSelOrderNo))
              mainPage.setSelectedArticle(newArtLi.toList, target)
              isPageRefreshReq = false
            }
            case _ => {
              val newAvgLi = newArtLi.map(_.avg)
              val sdNewLi  = masterList.filter(ele => newAvgLi.contains(ele.avg))
              mainPage.setSelectedArticle(sdNewLi, target)
            }
          }
          _masterList.clear()
          searhPnl.srchdesc.setDefaultModelObject("")
          searhPnl.isArticleBlockVisible = false
          onAbortSearch(target, isPageRefreshReq)
        } else {
          mainPage.showError("selectionFailed", target)
        }
      } catch {
        case e: Exception => {
          mainPage.showError("addArticleFailed", target)
          log.error("Article insert failed:" ,e)
        }
      } //end of try
    }
  

  val okSubmitLink = new MSAjaxLink[Boolean]("ok"){
      override val ajaxSettings = new MSAjaxSettings(){
	  var compSet: MSCompSettings = MSCompSettings(() => true, () => true)
	  val aclList: ListBuffer[AjaxCallListener]  =  ListBuffer[AjaxCallListener](BlockingAjaxCallListener())
	  val updateAjaxAttrbutesFct: (AjaxRequestAttributes) => AjaxRequestAttributes = (AjaxRequestAttributes) => {new AjaxRequestAttributes() }
   
  }
    def onClick(target: AjaxRequestTarget) {
    	okSubmitLinkOnClick(target)
    } //end of onClick
    def onError(target: AjaxRequestTarget) {}
//    override protected def getAjaxCallDecorator() = new BlockUIDecorator(true)
  }  
    
    
    
    //MSAjaxLink("ok", okSubmitLinkOnClick, articleResultForm) 
  articleResultForm.add(okSubmitLink)

  //#W6_E  

  /**
   * To respond on cancel click.
   */

//#W6S  
  var cancelSubmitLink = new MSAjaxLink[Boolean]("cancel") {
       override val ajaxSettings = new MSAjaxSettings(){
	  var compSet: MSCompSettings = MSCompSettings(() => true, () => true)
	  val aclList: ListBuffer[AjaxCallListener]  =  ListBuffer[AjaxCallListener](BlockingAjaxCallListener())
	  val updateAjaxAttrbutesFct: (AjaxRequestAttributes) => AjaxRequestAttributes = (AjaxRequestAttributes) => {new AjaxRequestAttributes() }
   
  }
   def onClick(target: AjaxRequestTarget) {
      onAbortSearch(target,false)
    }
    def onError(target: AjaxRequestTarget) {}
  }
  articleResultForm.add(cancelSubmitLink)
//  val cancelSubmitLinkOnClick = (target: AjaxRequestTarget) => onAbortSearch(target, false)
//  val cancelSubmitLink = MSAjaxLink("cancel", cancelSubmitLinkOnClick, articleResultForm)
//#W6E   

  def onAbortSearch = (target: AjaxRequestTarget, isPageRefreshReq:Boolean) => {
    println("...called onAbort")
    isPageRefreshReq match {
      case true => { searhPnl.closeModal(target);target.add(getPage())}
      case _    => searhPnl.closeModal(target)
  }
  }

  /**
   * To do the initialization operations.
   */
  def doInitialize = {
    try {
      if (_masterList.size > 0) {
        selectedRow = _masterList.head
        currArtIndex = _masterList.indexOf(selectedRow)
      } //end of size check.

    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:" ,e)
    }
  } //end of doInitialize

  /**
   * To capture the selected row in the result view.
   */
  def setSelectedObject(selVO: ArtResultEntity): Unit = selectedRow = selVO
}