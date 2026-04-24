package net.metrosystems.ufm.orderschema.osdefinition.comp

import scala.collection.JavaConversions._
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.markup.repeater.Item
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.behavior.setTabFocusOnLoad
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.orderschema.entity.OSGlue
import net.metrosystems.ufm.orderschema.osdefinition.entity.OsDetailsArticleEntity
import net.metrosystems.ufm.orderschema.osdefinition.entity.OsDetailsArticleGlue
import net.metrosystems.ufm.orderschema.osdefinition.entity.OsDetailsArticleGlue
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.orderschema.osdefinition.entity.OsDetailsArticleEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.util.MSCompEnabled
import net.metrosystems.base.web.component.util.MSCompVisibility
import net.metrosystems.base.web.component.util.MSCompOnConfigure
import org.apache.wicket.Component
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.ConfirmationListener

object OSDetailsArticlePanel {
  def apply(id: String, mainPage: OSDetailsScreen) = {
    new OSDetailsArticlePanel(id, mainPage)
  }
}

@serializable
class OSDetailsArticlePanel(id: String, mainPage: OSDetailsScreen) extends Panel(id) {
  val userId = mainPage.getLoggedInUserID()
  val glue = new OsDetailsArticleGlue(userId)
  
  var bEditable: Boolean = false
  var selGroup = mainPage.selGroup

  if (selGroup != null) {
    log.debug(" Selected orderschema group:" + selGroup._id + " name:" + selGroup.name)
    log.debug(" Selected orderschema Def:" + selGroup.selectedDefID)
  } else {
    log.debug(" Selected orderschema group IS NULL:" + selGroup)
  }

  /* To get the status of selected date */
  mainPage.determinePageParam
  var canEnable = !mainPage.isCurrentDt
  log.debug(" IS CURRENT DATE CHECK in OSArticlePanel" + mainPage.isCurrentDt)
  val osGlue = new OSGlue(Option(mainPage.getSelFilterEntity(true)))
  var masterList: ListBuffer[OsDetailsArticleEntity] = new ListBuffer()
  /* To load the initial data */
  loadInitialData()

  var pageSize = 20
  var selectedRow: OsDetailsArticleEntity = null

  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1
  var doLaunchOSGroupStorePanel = false

  var _masterList: ListBuffer[OsDetailsArticleEntity] = new ListBuffer()
  /* Sort the master list articles in ascending order */
  _masterList.appendAll(masterList.sortWith((a, b) => (a.art_no < b.art_no)))

  val osArticleResultForm = new Form("osArticleForm")
  this add (osArticleResultForm)
  osArticleResultForm.setOutputMarkupId(true)

  val articleWmc = new WebMarkupContainer("maingroupwmc")
  articleWmc.setOutputMarkupId(true)
  osArticleResultForm.add(articleWmc)

  // create Header Information
  var linkMap = ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();

  var isAllSelected = false
  MSAjaxCheckBox("headcheck", VarModel(isAllSelected,
    (bool: Boolean) => {
      isAllSelected_=(bool);
      masterList.foreach(_.selected_=(isAllSelected))
    }),

    (target: AjaxRequestTarget) => { log.debug("headcheck" + isAllSelected);
                                     if (isAllSelected) {
                                       bEditable = isAllSelected
                                       target.add(lnkArticleChange)
                                     } else { bEditable = false }
                                     target add articleWmc },
    articleWmc)
  articleWmc add createIndicatingAjaxLink("sortgroupLnk", linkMap)
  articleWmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  articleWmc add createIndicatingAjaxLink("varLnk", linkMap)
  articleWmc add createIndicatingAjaxLink("bdleLnk", linkMap)
  articleWmc add createIndicatingAjaxLink("subsysNumberLnk", linkMap)
  articleWmc add createIndicatingAjaxLink("artdescLnk", linkMap)
  articleWmc add createIndicatingAjaxLink("sortTextLnk", linkMap)
  articleWmc add createIndicatingAjaxLink("sizeTextLnk", linkMap)
  articleWmc add createIndicatingAjaxLink("contentBuyingBundleLnk", linkMap)
//  articleWmc add createIndicatingAjaxLink("promotionLnk", linkMap)
  
//  articleWmc add createIndicatingAjaxLink("var-noLnk", linkMap)
  

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        masterList.clear(); masterList.appendAll(_masterList.toList);
        _masterList.clear();

        var sortingAlg = this.getId() match {
          case ("sortgroupLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => {
            if (a1.sgNr == null) true else if (a2.sgNr == null) false else if (a1.sgNr < a2.sgNr) true else false
          }
          case ("sortgroupLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => {
            if (a1.sgNr == null) false else if (a2.sgNr == null) true else if (a1.sgNr > a2.sgNr) true else false
          }
          case ("artnoLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_no < a2.art_no) true else false
          case ("artnoLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_no > a2.art_no) true else false
          case ("artdescLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_bez < a2.art_bez) true else false
          case ("artdescLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_bez > a2.art_bez) true else false
          case ("varLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.varnr < a2.varnr) true else false
          case ("varLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.varnr > a2.varnr) true else false
          //          case ("var-noLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.varnr < a2.varnr) true else false
          //          case ("var-noLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.varnr > a2.varnr) true else false
          case ("bdleLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.gebi_nr < a2.gebi_nr) true else false
          case ("bdleLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.gebi_nr > a2.gebi_nr) true else false
          case ("subsysNumberLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.subSys < a2.subSys) true else false
          case ("subsysNumberLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.subSys > a2.subSys) true else false
          
          case ("sortTextLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => {
            if (a1.sorten_text == null) true else if (a2.sorten_text == null) false else if (a1.sorten_text < a2.sorten_text) true else false
          }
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
//            if (a1.promotion == null) false else if (a2.promotion == null) true else if (a1.promotion < a2.promotion) true else false
//          case ("promotionLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) =>
//            if (a1.promotion == null) true else if (a2.promotion == null) false else if (a1.promotion > a2.promotion) true else false
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _masterList.appendAll(masterList.sortWith(sortingAlg))

        /* tell the AJAX request target to render the container anew */
        target.add(articleWmc)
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

      val artselect = item.getModelObject()
      MSAjaxCheckBox("check"
          , VarModel(artselect.selected, artselect.selected_=)
          , (target: AjaxRequestTarget) => 
            	{ bEditable = _masterList.filter(_.selected == true).size > 0 // checks for at least one clicked Article
            	  target.add(lnkArticleChange)} // setting Link editable
          , wmc)
      wmc.add(new MSLabel("sortgroup", VarModel((artselect.sgNr) match { case "0" => "" case _ => artselect.sgNr })).setVisible(linkMap.get("sortgroupLnk").get.isVisible))
      wmc add (MSLabel("artno", VarModel(artselect.art_no.toString())).setVisible(linkMap.get("artnoLnk").get.isVisible))
      wmc add (MSLabel("artdesc", VarModel(artselect.art_bez)).setVisible(linkMap.get("artdescLnk").get.isVisible))
      wmc add (MSLabel("var", VarModel(artselect.varnr)).setVisible(linkMap.get("varLnk").get.isVisible))
//      wmc add (MSLabel("var-no", VarModel(artselect.varnr.toString())).setVisible(linkMap.get("var-noLnk").get.isVisible))
      wmc add (MSLabel("bdle", VarModel(artselect.gebi_nr.toString())).setVisible(linkMap.get("bdleLnk").get.isVisible))
      wmc.add(new MSLabel("subsysNumber", VarModel(if(artselect.subSys==0)"" else artselect.subSys )).setVisible(linkMap.get("subsysNumberLnk").get.isVisible))
      wmc.add(new MSLabel("sortText", VarModel(artselect.sorten_text)).setVisible(linkMap.get("sortTextLnk").get.isVisible))
      wmc.add(new MSLabel("sizeText", VarModel(artselect.sizeText)).setVisible(linkMap.get("sizeTextLnk").get.isVisible))
      wmc.add(new MSLabel("contentBuyingBundle", VarModel(artselect.cbb)).setVisible(linkMap.get("contentBuyingBundleLnk").get.isVisible))
//      wmc.add(new MSLabel("promotion", VarModel(artselect.promotion)).setVisible(linkMap.get("promotionLnk").get.isVisible))

    }
  }
  articleWmc.add(listview)
  //var cb = $(this).find('input:checkbox');cb.prop('checked', !cb.prop('checked'));
  articleWmc.add(TableClickSelectionBehavior("#artTab"))
  articleWmc.add(new TableHighlightBehavior("#artTab"))

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", listview, linkMap.values.toList, false,
    (c: MSIndicatingAjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: MSIndicatingAjaxLink[String]) => c.isVisible(),
    (c: MSIndicatingAjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      //      setProperParent(true, target)
//      <!-- MBO201204-->
      doInitialize
      //      articleWmc.add(artListDataView)
      target add articleWmc

    } //end of onAjaxEvent 
  };

  artListPager.colSelectLnk.setVisibilityAllowed(false)
  articleWmc.add(artListPager)
  //end of

  def setSelectionData(item: Item[OsDetailsArticleEntity]) = {
    selectedRow = item.getModelObject()
    currArtOnPaginatorIndex = item.getIndex() + 1
    currArtIndex = _masterList.indexOf(selectedRow)
  }

  /**
   * To reload the articles with new list of artil
   */
  def reloadArticles(osdArticleLi: ListBuffer[OsDetailsArticleEntity], target: AjaxRequestTarget): Unit = {
    try {
      _masterList.clear()
      _masterList.appendAll(osdArticleLi.sortWith((a, b) => (a.art_no < b.art_no)))
      target.add(articleWmc)
    } catch {
      case e: Throwable => log.error("",e)
    }
  } //end of reloadArticles 

  /**
   * To reload the data by responding the refresh btton.
   */
  def doRefresh(target: AjaxRequestTarget) = {
    try {
      var selDefOption = selGroup.getSelectedDef()
      if (selDefOption != None) {
        val orgDef = selDefOption.get

        /* Set the glue (which is having filter) to the OSGroupDefEntity */
        orgDef.osGlue_=(osGlue)

        orgDef.reloadOsArticles
        reloadArticles(orgDef.osArticles, target)
      }
    } catch {
      case e: Exception => log.error("Unable to refresh the article data, " ,e)
    }
  } //end of doRefresh  

  /**
   * To open the search article panel.
   */
//#W6S
//  var btnAddArticle = new MSAjaxLink("AddArticle") {
//    def onClick(target: AjaxRequestTarget) = {
//      /* To open a model dialog */
//      try {
//        if (selGroup.isValidRangeDef()) {
//          mainPage.removeMsg(target)
//          mainPage.openModalSearch(mainPage.artSearch, target)
//        } else {
//          mainPage.showInfo("osDefOperationNotPossible", target)
//        }
//      } catch { case e: Throwable => log.error("",e) }
//    } //end of onClick
//
//    def onError(target: AjaxRequestTarget) = {
//      log.debug("Lauch article search panel, to add the selected articles throw an Error.")
//    }
//
//    override def onConfigure() = {
//      super.onConfigure
//      setEnabled(canEnable)
//    }
//  };
//  articleWmc add btnAddArticle
  val btnAddArticleOnClick=(target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN}  OSDetails Add Article process started")
      /* To open a model dialog */
      try {
        if (selGroup.isValidRangeDef()) {
          mainPage.removeMsg(target)
          mainPage.openModalSearch(mainPage.artSearch, target)
        } else {
          mainPage.showInfo("osDefOperationNotPossible", target)
        }
      } catch { case e: Throwable => log.error("",e) }
      log.info(s"${RootAppConstants.TRANS_END} OSDetails Add Article process process Ended")
    } //end of onClick

    val btnAddArticleOnError=(target: AjaxRequestTarget) => {
      log.debug("Lauch article search panel, to add the selected articles throw an Error.")
    }

  val btnAddArticleSettings = MSCompSettings( ()=>{true}, ()=>{canEnable}  )
  var btnAddArticle =  MSAjaxLink("AddArticle",btnAddArticleOnClick ,btnAddArticleOnError,articleWmc)(btnAddArticleSettings)
//#W6E

  /**
   * To delete the selected articles
   */
//#W6S
//  var btnDeleteArticle = new MSAjaxLink("DeleteArticle") {
//    def onClick(target: AjaxRequestTarget) = {
//      /* To open a model dialog */
//      try {
//        if (selGroup.isValidRangeDef()) {
//          onDeleteClick(target)
//        } else {
//          mainPage.showInfoMsg("osDefOperationNotPossible", target)
//        }
//      } catch { case e: Throwable => log.error("",e) }
//    } //end of onClick
//
//    def onError(target: AjaxRequestTarget) = {
//      log.debug("To delete the selected articles")
//    }
//
//    override def onConfigure() = {
//      super.onConfigure
//      setEnabled(canEnable)
//    }
//    
//    /* To get the confirmation dialog before delete article and on Ok also shows the wait cursor 
//     * QC_18303 fix */
//    override def getAjaxCallDecorator(): IAjaxCallDecorator = {
//      new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
//        override def preDecorateScript(script: CharSequence): CharSequence = {
//          var conMsg = mainPage.getKeyVal("deleteConfirmation")
//          "if(!confirm('" + conMsg + "')) {return false;}" +
//            "else {$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"../../.././img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}" + script
//        }
//        override def decorateOnSuccessScript(comp: Component, script: CharSequence): CharSequence = {
//          "$.unblockUI();" + script
//        }
//        override def decorateOnFailureScript(comp: Component, script: CharSequence): CharSequence = {
//          "$.unblockUI();" + script
//        }
//      };
//    } //end of getAjaxCallDecorator
//
//    /* To get the confirmation dialog before delete the record 
//    override def getAjaxCallDecorator(): IAjaxCallDecorator = {
//      new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
//        override def preDecorateScript(script: CharSequence): CharSequence = {
//          var conMsg =mainPage.getKeyVal("deleteConfirmation")
//          "if(!confirm('" + conMsg + "')) return false;" + script
//        }
//      };
//    } //end of getAjaxCallDecorator*/
//  };
//  articleWmc add btnDeleteArticle
  val btnDeleteArticleOnClick=(target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN}  OSDetails delete Article process started")
      /* To open a model dialog */
      try {
        if (selGroup.isValidRangeDef()) {
          onDeleteClick(target)
        } else {
          mainPage.showInfoMsg("osDefOperationNotPossible", target)
        }
      } catch { case e: Throwable => log.error("",e) }
      log.info(s"${RootAppConstants.TRANS_END} OSDetails delete Article process process Ended")
    } //end of onClick

    val btnDeleteArticleOnError=(target: AjaxRequestTarget) => {
      log.debug("To delete the selected articles")
    }
  var btnDeleteArticle = MSAjaxLink("DeleteArticle",btnDeleteArticleOnClick, btnDeleteArticleOnError, articleWmc)(
       MSAjaxSettings(ConfirmationListener(mainPage, "artDeleteConfirmation"),btnAddArticleSettings)) 
//  btnDeleteArticle.ajaxSettings.aclList.+:(ConfirmationBehavior(mainPage, "deleteConfirmation"))
//#W6E
  /**
   * To change the OS of Articles
   */
  def getMSSet(): MSCompSettings = MSCompSettings(() => true, () => bEditable )
  val ajaxFctClick = { (target: AjaxRequestTarget) => { mainPage.openModalOS(target) } }
  val ajaxFctErr = { (target: AjaxRequestTarget) => log.debug("Launch article oschange panel, to change the os of selected articles throw an Error.")}
  val lnkArticleChange = MSAjaxLink("ChngOS", ajaxFctClick, ajaxFctErr, articleWmc)(getMSSet)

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

  /**
   * Method to respond for button panel save.
   */
  def onSaveClick(target: AjaxRequestTarget) {
    log.debug("Button click is triggered in OSMGroup class")
    log.info(s"${RootAppConstants.TRANS_BEGIN}  OSMGroup parameters save process started")
    try {
      /* synchronize Values with DB */
      if (glue.doSync(_masterList)) {
        //          resetGroup(target)
        mainPage.showInfo("saveOSArticleParamsSuccess", target)
        mainPage.btnPanel.setBtnEnabled(false, target)

      } else mainPage.showError("saveOSArticleParamsFailed", target)

    } catch {
      case e: Exception => {
        log.error("Save Group params failed, reason:" ,e)
        var userMsg = getUserMessage(e)
        if (userMsg.trim().equals("")) {
          mainPage.showErrorMsg(mainPage.getKeyVal("saveOSMGroupParamsFailed") + ":" + e.getMessage(), target)
        } else {
          mainPage.showErrorMsg(mainPage.getKeyVal("saveOSMGroupParamsFailed") + ":" + userMsg, target)
        }
      }
    }
    log.info(s"${RootAppConstants.TRANS_END} OSMGroup parameters save process process Ended")
  } //end of save click    

  /**
   * Method to respond for button panel save.
   */
  def onDeleteClick(target: AjaxRequestTarget) {
    log.debug("Button delete click is triggered in OSMGroup class")
    
    /* To open a model dialog, for edit operation. */
    try {
      log.debug("Do delete store schedule operation")
      mainPage.removeMsg(target)
      var selDefOption = selGroup.getSelectedDef()
      if (selDefOption != None) {
        val orgDef = selDefOption.get
        var selDefCopy = UFMUtils.deepCopy(orgDef)
        val selOSArtLi = selDefCopy.osArticles.filter(_.selected)
        val artToDelete = new ListBuffer[OsDetailsArticleEntity]()
        val artPartOfAssortment = new ListBuffer[OsDetailsArticleEntity]()
        val assortArtSb = new StringBuffer()
        selOSArtLi.foreach(art => {
          val avg = ArtVarGeb(art.art_no, art.varnr, art.gebi_nr)
          val refDate = if (art.validFrom.compareTo(DateUtil.today) > 0) art.validFrom else DateUtil.today
          val assortmentMap = RootApp.proxyMD.getArticleInfoMap(refDate, avg)
          if (assortmentMap.size > 0 && assortmentMap.get(avg).head.toDate.compareTo(DateUtil.today) > 0) artPartOfAssortment.append(art) else artToDelete.append(art)
        })

        if (artPartOfAssortment.size > 0) {
          artPartOfAssortment.toList.foreach(art => {
            assortArtSb.append(ArtVarGeb(art.art_no, art.varnr, art.gebi_nr) + ";")
          })
          mainPage.showErrorMsg(assortArtSb.toString() + mainPage.getKeyVal("OSAssortmentArtDel"), target)
        }

        if (artToDelete.size > 0) {
          selDefCopy.osArticles_=(artToDelete)
          val sbMsg = osGlue.doDeleteOSArticles(selDefCopy, userId, null)
          if (sbMsg.length() == 0) {
            val selOSArtLi = orgDef.osArticles.filter(_.selected)
            orgDef.osArticles.--=(artToDelete)

            /* Clear the existing list, and add new list */
            _masterList.clear()
            _masterList.appendAll(orgDef.osArticles.sortWith((a, b) => (a.art_no < b.art_no)))
            target.add(articleWmc)
            mainPage.showInfo("osdScheduleDeleteArticleSuccess", target)
          } else {
            mainPage.showError("osExportFiled", target)
            mainPage.showErrorMsg(sbMsg.toString(), target)
          } //end of delete check. 
        }
      } //end of existence check.    	    	
    } catch {
      case e: Exception => {
        mainPage.showError("osdScheduleDeleteArticleFailed", target)
        mainPage.showErrorMsg(e.getMessage(), target)
        log.error("OS Article deletion failed:" ,e)
      }
    }
   } //end of onDeleteClick

  /**
   * To get the exception related user message.
   */
  def getUserMessage(e: Exception): String = {
    var usrMsg = ""
    var expMsg = e.toString()
    usrMsg
  } //end of matchName

  /**
   * To load the initial data, base don the selected os group and os definition.
   */
  def loadInitialData(): Unit = {
    if (selGroup != null) {
      var defsLi = selGroup.lbDefs
      if (defsLi != null && defsLi.size > 0) {

        /* Set the glue (which is having filter) to the OSGroupDefEntity */
        defsLi.foreach(osDef => osDef.osGlue_=(osGlue))

        if (selGroup.selectedDefID == None || selGroup.selectedDefID.get == -1) masterList = defsLi(0).osArticles
        else {
          val selDefLi = defsLi.filter(_._id.get == selGroup.selectedDefID.get)
          if (selDefLi != null && selDefLi.size > 0) {
            masterList = selDefLi(0).osArticles
          }
        }
      }
    } //end of null check.
  } //end of loadInitialData

  def setSelectedParentObject(selVO: OsDetailsArticleEntity): Unit = selectedRow = selVO
}