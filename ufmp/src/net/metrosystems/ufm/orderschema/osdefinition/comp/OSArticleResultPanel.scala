package net.metrosystems.ufm.orderschema.osdefinition.comp

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ListBuffer, ListMap}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.{MSAjaxLink, MSIndicatingAjaxLink}
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.orderschema.entity.OSGlue
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.ufm.orderschema.osdefinition.entity.OsDetailsArticleEntity
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl

class OSArticleResultPanel(id: String, var masterList: List[OsDetailsArticleEntity], mainPage: OSDetailsScreen) extends Panel(id) {

  var selectedRow: OsDetailsArticleEntity = null
  val osGlue = new OSGlue(Option(mainPage.getSelFilterEntity(true)))
  var pageSize = 20

  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1
  var doCallNextButton = false
  
  def getDoCallNextButton() = doCallNextButton

  var okSubmitLink = MSAjaxLink("ok", 
    (target: AjaxRequestTarget) => {
      try {
        if (mainPage.selectedPanel != null && mainPage.selectedPanel.isInstanceOf[OSDetailsArticlePanel]) {
          var osdArticlePanel = mainPage.selectedPanel.asInstanceOf[OSDetailsArticlePanel]
          val newArtLi = masterList filter (_.selected.equals(true))

          var osgDefEntityOption = mainPage.selGroup.getSelectedDef()
          if (osgDefEntityOption != None) {
            var osgDefEntyCopy = UFMUtils.deepCopy(osgDefEntityOption.get)
            osgDefEntyCopy.osArticles.clear()
            osgDefEntyCopy.osArticles.appendAll(newArtLi)

            val sbMsg = osGlue.doInsertOSArticles(osgDefEntyCopy, mainPage.getLoggedInUserID, null, true)
            
            val dbOSGDefEntyLi = osGlue.loadOSDef(osgDefEntyCopy.disID)
            
            /* (QC_16954 related fix) Set the glue which is having filter entity */
            dbOSGDefEntyLi.foreach(ele => ele.osGlue_=(osGlue))
            
            /* To get the message */
            if (sbMsg.toString() contains ("OLERR:")) {
              mainPage.showErrorMsg(mainPage.getKeyVal("OSOverLappingValidity") + ": " + sbMsg.toString().substring(6), target)
            } else if (sbMsg != null && sbMsg.length() > 0) {
              mainPage.showError("osExportFiled", target)
              mainPage.showErrorMsg(sbMsg.toString(), target)
            } else {
            if (dbOSGDefEntyLi.size > 0) {
              var dbDefEnty = dbOSGDefEntyLi(0)
              /* Clear the existing list of articles */
              osdArticlePanel._masterList.clear; osdArticlePanel.masterList.clear;

              /* Populate the new list of articles(old + new articles) */
              osdArticlePanel._masterList.++=:(dbDefEnty.osArticles)
              osdArticlePanel._masterList.foreach(_.selected = false)
              osdArticlePanel.masterList.++=(osdArticlePanel._masterList)
            } //end of db def size check.
              mainPage.artSearch.articleSPanel.isArticleBlockVisible = false
              mainPage.onAbortSearch(target)
              mainPage.showInfo("osdScheduleAddArticleSuccess", target)
            }
          } //end of selected def none check.         
        } //end of type check
      } catch {
        case e: Exception => {
          mainPage.showError("osdScheduleAddArticleFailed", target)
          mainPage.showErrorMsg(e.getMessage(), target)
          log.error("Article insert failed:" ,e)
        }
      }//end of try
    })

  var cancelSubmitLink = MSAjaxLink("cancel", 
    (target: AjaxRequestTarget) => {
        mainPage.artSearch.articleSPanel.isArticleBlockVisible=false
    	mainPage.onAbortSearch(target)
     })

  val osArticleResultForm = new Form("osArticleResultForm")
  this add (osArticleResultForm)
  osArticleResultForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("maingroupwmc")
  mainwmc.setOutputMarkupId(true)
  osArticleResultForm.add(mainwmc)
  osArticleResultForm.add(okSubmitLink)
  osArticleResultForm.add(cancelSubmitLink)

  var _masterList: ListBuffer[OsDetailsArticleEntity] = new ListBuffer()
  /* Sort the master list articles in ascending order */
  _masterList.++=:(masterList.sortWith((a, b) => (a.art_no < b.art_no)))

  // create Header Information
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  var isAllSelected = false
  MSAjaxCheckBox("headcheck", VarModel(isAllSelected,
    (bool: Boolean) => {
      isAllSelected_=(bool);
      //      isAllSelected = !isAllSelected;
      masterList.foreach(_.selected_=(isAllSelected))
    }),
    (target: AjaxRequestTarget) => { log.debug("headcheck" + isAllSelected); target add mainwmc },
    mainwmc)
  
  mainwmc add createIndicatingAjaxLink("sortgroupLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bdleLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysNumberLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artdescLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("sizeTextLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("contentBuyingBundleLnk", linkMap)
//  mainwmc add createIndicatingAjaxLink("promotionLnk", linkMap)
  
//  mainwmc add createIndicatingAjaxLink("var-noLnk", linkMap)
  

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable{
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        masterList = Nil; masterList.++=(_masterList.toList);
        _masterList.clear();

        /* prepend the newly added articles to the existing master list */
        /* Sorting shall be done for any of the other columns 
           First clear the current list */
        /* _masterList.clear(); */

        var sortingAlg = this.getId() match {
          case ("sortgroupLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => {
            if (a1.sgNr == null) true else if (a2.sgNr == null) false else if (a1.sgNr < a2.sgNr) true else false
          }
          case ("sortgroupLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => {
            if (a1.sgNr == null) false else if (a2.sgNr == null) true else if (a1.sgNr > a2.sgNr) true else false
          }
          case ("artnoLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_no < a2.art_no) true else false
          case ("artnoLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_no > a2.art_no) true else false
          case ("varLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.varnr < a2.varnr) true else false
          case ("varLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.varnr > a2.varnr) true else false
          case ("bdleLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.gebi_nr < a2.gebi_nr) true else false
          case ("bdleLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.gebi_nr > a2.gebi_nr) true else false
            case ("subsysNumberLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.subSys < a2.subSys) true else false
          case ("subsysNumberLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.subSys > a2.subSys) true else false
          case ("artdescLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_bez < a2.art_bez) true else false
          case ("artdescLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_bez > a2.art_bez) true else false
          case ("sortTextLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => {
            if (a1.sorten_text == null) false else if (a2.sorten_text == null) true else if (a1.sorten_text > a2.sorten_text) true else false
          }

          case ("sizeTextLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => {
            if (a1.sizeText == null) true else if (a2.sizeText == null) false else if (a1.sizeText < a2.sizeText) true else false
          }
          case ("sizeTextLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => {
            if (a1.sizeText == null) false else if (a2.sizeText == null) true else if (a1.sizeText > a2.sizeText) true else false
          }
          case ("contentBuyingBundleLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.cbb < a2.cbb) true else false
          case ("contentBuyingBundleLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.cbb > a2.cbb) true else false
//          case ("promotionLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) =>
//	        if (a1.promotion == null) false else if (a2.promotion == null) true else if (a1.promotion < a2.promotion) true else false
//          case ("promotionLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) =>
//	        if (a1.promotion == null) true else if (a2.promotion == null) false else if (a1.promotion > a2.promotion) true else false
//          case ("var-noLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.varnr < a2.varnr) true else false
//          case ("var-noLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.varnr > a2.varnr) true else false
          
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))

        /* now add/replace the data view anew and by doing this the newly created sorted list will be taken. */
        //        mainwmc.addOrReplace(osGroupListDataView)

        /* tell the AJAX request target to render the container anew */
        target.add(mainwmc)
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  var ldv = new ListDataProvider[OsDetailsArticleEntity](_masterList)
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
if(userPreferedRows!=0)pageSize=userPreferedRows
  //start of ListView
  val listview = new DataView[OsDetailsArticleEntity]("listview", ldv, pageSize) {
    val serialVersionUID = 1L

    @Override
    def populateItem(item: Item[OsDetailsArticleEntity]) {

      /* This WebMarkupContainer will hold a master record and all of the detail records
	         this is necessary if one needs to do something which shall effect a master record 
	         and all its detail records e.g. even/odd colorscheme */
      //#W6S
      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _masterList.indexOf(selectedRow)
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
//      val wmc = new RowWMC("wmc", item,(target: AjaxRequestTarget,item:  Item[OsDetailsArticleEntity]) => {}, () => {
//        val absoluteIndex = _masterList.indexOf(selectedRow)
//        val relIndex = absoluteIndex % (getItemsPerPage())
//        relIndex.toInt
//      })
      //#W6E
      wmc.setOutputMarkupId(true)
      item add wmc

      val artsearch = item.getModelObject()
      //      MSAjaxCheckBox("check", VarModel(artsearch.selected, artsearch.selected_=),
      //        (target: AjaxRequestTarget) => { println("check") }, wmc)
      MSAjaxCheckBox("check", VarModel(artsearch.selected, artsearch.selected_=),
        (target: AjaxRequestTarget) => { log.debug("check")
          setSelectedParentObject(artsearch)
          selectedRow.setChangeType(StateChangeType.ADD)}, wmc)
        
      wmc.add(new MSLabel("sortgroup", VarModel((artsearch.sgNr) match { case "0" => "" case _ => artsearch.sgNr })).setVisible(linkMap.get("sortgroupLnk").get.isVisible))
      wmc add (MSLabel("artno", VarModel(artsearch.art_no.toString())).setVisible(linkMap.get("artnoLnk").get.isVisible))
      wmc add (MSLabel("artdesc", VarModel(artsearch.art_bez)).setVisible(linkMap.get("artdescLnk").get.isVisible))
      wmc add (MSLabel("var", VarModel(artsearch.varnr)).setVisible(linkMap.get("varLnk").get.isVisible))
//      wmc add (MSLabel("var-no", VarModel(artsearch.varnr.toString())).setVisible(linkMap.get("var-noLnk").get.isVisible))
      wmc add (MSLabel("bdle", VarModel(artsearch.gebi_nr.toString())).setVisible(linkMap.get("bdleLnk").get.isVisible))
      artsearch.best_schema_xd_id = mainPage.pageParam.get("paramDefId").toInt()
      wmc.add(new MSLabel("subsysNumber", VarModel(artsearch.subSys)).setVisible(linkMap.get("subsysNumberLnk").get.isVisible))
      wmc.add(new MSLabel("sortText", VarModel(artsearch.sorten_text)).setVisible(linkMap.get("sortTextLnk").get.isVisible))
      wmc.add(new MSLabel("sizeText", VarModel(artsearch.sizeText)).setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      wmc.add(new MSLabel("contentBuyingBundle", VarModel(artsearch.cbb)).setVisible(linkMap.get("contentBuyingBundleLnk").get.isVisible))
//      wmc.add(new MSLabel("promotion", VarModel(artsearch.promotion)).setVisible(linkMap.get("promotionLnk").get.isVisible))
    }
  }
  mainwmc.add(listview)

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", listview, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable ) => c.getId(),
    (c: AjaxLink[String] ) => c.isVisible, 
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      //      setProperParent(true, target)
//      <!-- MBO201204-->
      doInitialize
      //      mainwmc.add(artListDataView)
      target add mainwmc

    } //end of onAjaxEvent 
  };
  artListPager.colSelectLnk.setVisibilityAllowed(false)
  mainwmc.add(artListPager)
  //end of

  def setSelectionData(item: Item[OsDetailsArticleEntity]) = {
    selectedRow = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _masterList.indexOf(selectedRow)
  }

  def doInitialize = {
    try {
      if (_masterList.size > 0) {
        selectedRow = _masterList.head
        currArtIndex = _masterList.indexOf(selectedRow)
      } //end of size check.

      /* To initiate the article title for store panel header */
      //storeArtTile = setArticleTitleInfo(selectedArticle)
    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:" ,e)
    }
  } //end of doInitialize

  def setSelectedParentObject(selVO: OsDetailsArticleEntity): Unit = selectedRow = selVO
  
}