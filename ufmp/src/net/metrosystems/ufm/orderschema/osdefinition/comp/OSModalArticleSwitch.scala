package net.metrosystems.ufm.orderschema.osdefinition.comp

//import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.ListMap
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.form.ListChoice
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider
import org.apache.wicket.model.ResourceModel
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.orderschema.osdefinition.OSDetailsScreen
import net.metrosystems.ufm.orderschema.osdefinition.entity.OSModalArticleSwitchEntity
import net.metrosystems.ufm.orderschema.osdefinition.entity.OSModalArticleSwitchGlue
import net.metrosystems.ufm.orderschema.osdefinition.entity.OsDetailsArticleEntity
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.link.{ MSAjaxLink, MSAjaxSubmitLink, MSIndicatingAjaxLink }
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil



class OSModalArticleSwitch(id: String, modal: MSModalWindow, mainPage: OSDetailsScreen) extends Panel(id) {
  
  var pageSize = 20
  var currArtIndex = -1
  var currArtOnPaginatorIndex = 1
  var doCallNextButton = false
  var selectedRow: OsDetailsArticleEntity = null
  //def showInfo    = mainPage.showMsg(_: String, _: AjaxRequestTarget, msgType = "info") 
  def title = new ResourceModel("osMoveModalTitle").getObject().trim()
  modal.setTitle(title);
 
  add (new MSLabel("currentOsText", VarModel("Current OS")))

  /**
   * olsOS = Selected Articles which should be switched. 
   */
  val olsOS = (mainPage.rootPageParameters.get("paramGroupId").toString() + " " 
             + mainPage.rootPageParameters.get("paramGroupName").toString())
  add (new MSLabel("curOS", VarModel(olsOS)))             

  var osMoveForm = new Form("osMoveForm") {}
  osMoveForm.setOutputMarkupId(true)
  this.add(osMoveForm)

  val articleWmc = new WebMarkupContainer("articleWmc")
  articleWmc.setOutputMarkupId(true)
  osMoveForm add articleWmc

  val osdArticlePanel = mainPage.selectedPanel.asInstanceOf[OSDetailsArticlePanel]
  val articleList: ListBuffer[OsDetailsArticleEntity] = new ListBuffer()
  articleList.++=:(osdArticlePanel.masterList filter (_.selected.equals(true)))
  
  var _articleList: ListBuffer[OsDetailsArticleEntity] = new ListBuffer()
  /* Sort the article list articles in ascending order */
  _articleList.++=:(articleList.sortWith((a, b) => (a.art_no < b.art_no)))
  
  val linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();

  def createIndicatingAjaxLink(id: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable]) = {
    /* The ascendingSort variable stores the sorting order and switches to the other value after a 
      sorting has been done. */
    var ascendingSort = true

    /* A new Link is being created with the sorting mechanism inside the onClick method */
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /* Clear the master list */
        articleList.clear; articleList.++=(_articleList.toList);
        _articleList.clear;

        /* prepend the newly added articles to the existing master list */
        /* Sorting shall be done for any of the other columns 
           First clear the current list */
        /* _masterList.clear(); */

        var sortingAlg = this.getId() match {
          case ("artnoLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_no < a2.art_no) true else false
          case ("artnoLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_no > a2.art_no) true else false
          case ("artdescLnk") if ascendingSort => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_bez < a2.art_bez) true else false
          case ("artdescLnk") => (a1: OsDetailsArticleEntity, a2: OsDetailsArticleEntity) => if (a1.art_bez > a2.art_bez) true else false
        } //end of match

        /* switch sorting order so that next time sorting will be done the other way round */
        ascendingSort = !ascendingSort
        _articleList.appendAll(articleList.sortWith(sortingAlg))

        /* tell the AJAX request target to render the container anew */
        target.add(articleWmc)
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink
    
  articleWmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  articleWmc add createIndicatingAjaxLink("artdescLnk", linkMap)
  
  /**
   * Display Data
   */
  var ldv = new ListDataProvider[OsDetailsArticleEntity](articleList)
  /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
if(userPreferedRows!=0)pageSize=userPreferedRows
  val listview = new DataView[OsDetailsArticleEntity]("osArticle", ldv, pageSize) {
    @Override
    def populateItem(item: Item[OsDetailsArticleEntity]) {

      val wmc = new RowWMC("wmc", item, () => {
        val absoluteIndex = _articleList.indexOf(item.getModelObject())
        val relIndex = absoluteIndex % (getItemsPerPage())
        relIndex.toInt
      })
//      val wmc = new RowWMC("wmc", item, (target: AjaxRequestTarget,item:  Item[OsDetailsArticleEntity]) => {},() => {
//        val absoluteIndex = _articleList.indexOf(item.getModelObject())
//        val relIndex = absoluteIndex % (getItemsPerPage())
//        relIndex.toInt
//      })      
      wmc.setOutputMarkupId(true)
      item add wmc

      val artselect = item.getModelObject()
      wmc add (MSLabel("artno", VarModel(artselect.art_no.toString())).setVisible(true))
      wmc add (MSLabel("artdesc", VarModel(artselect.art_bez.toString())).setVisible(true))
    }
  }
  articleWmc.add(listview)

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", listview, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => c.setVisible(s),this.getClass.getSimpleName) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      /* Set the proper parent once the page is changed.*/
      //      setProperParent(true, target)
//      <!-- MBO201204-->
      doInitialize
      //      mainwmc.add(artListDataView)
      target add articleWmc

    } //end of onAjaxEvent 
  };
  artListPager.colSelectLnk.setVisibilityAllowed(false)
  articleWmc.add(artListPager)
  //end of

  def doInitialize = {
    try {
      if (_articleList.size > 0) {
        selectedRow = _articleList.head
        currArtIndex = _articleList.indexOf(selectedRow)
      } //end of size check.

      /* To initiate the article title for store panel header */
      //storeArtTile = setArticleTitleInfo(selectedArticle)
    } catch {
      case e: Exception => log.error(" Aricle list initialization failed:" ,e)
    }
  } //end of doInitialize

  var toOsText = new MSLabel("toOsText", VarModel("to OS"))
  osMoveForm.add(toOsText)

  // retrieve all OSGroups
  var masterList: List[OSModalArticleSwitchEntity] = null

  var valid = new OSModalArticleSwitchGlue().loadValid(articleList)
  if (valid.isEmpty) { 
    masterList = new OSModalArticleSwitchGlue().loadOSe(mainPage.rootPageParameters.get("paramGroupId").toInt())
    log.info("loadOSe" + masterList)
  } 
  else { 
    masterList = new OSModalArticleSwitchGlue().loadOSf(articleList)
    log.info("loadOSf" + masterList)
  }  
  
  /** Prepare ListChoice to set new OSGroup
   * 1. make a copy for different result sets
   * 1.1 osWithCurrGroup
   * 1.2 osPossibleNewGroups
   * 2. find different OSGroupId to the used
   * 3. create a Key - groupBy
   * 4. set keySet
   */ 
  val osPossibleNewGroups = masterList // copy
  
  val osWithCurrGroup = masterList.groupBy(a => a.defGrpId + " " + a.bez)
  osWithCurrGroup.keySet
  
  val osgList = osPossibleNewGroups.filterNot(b => (b.defGrpId == mainPage.rootPageParameters.get("paramGroupId").toInt())).groupBy(a => a.defGrpId + " " + a.bez)
  osgList.keySet
  val osSelArtList = new ListBuffer[String]() ++ osgList.keys
  
  var newOSGList: String = ""
  var bEditable = false 
  
  val osList = new ListChoice[String]("osList", VarModel(newOSGList, newOSGList_= ), osSelArtList) 
  osList.add(new AjaxFormComponentUpdatingBehavior("onchange") { 
    override def onUpdate(target: AjaxRequestTarget) { bEditable = true; target.add(osMoveForm); } //end of onUpdate
  })
  osList.setOutputMarkupId(true)
  osMoveForm.add(osList)
  
  /** Submit Link Behaviour 
   * 1. getMSSetSubmitLnk 	-> MSSettings
   * 2. ajaxFctSubmitOk 	-> Submit Handling
   * 3. ajaxFctSubmitErr 	-> Error Handling
   * 4. lnkOkSubmit      	-> MSAjaxSubmitLink Parameter
   */
  def getMSSetSubmitLnk(): MSCompSettings = MSCompSettings( () => true, () => bEditable )
  
  val ajaxFctSubmitOk = { (target: AjaxRequestTarget, form : Form[_]) => {
    /** Transction Handling over several statements */
    val con = RootApp.datasource.getConnection()
    val osModalGlue = new OSModalArticleSwitchGlue()
   
    /**
     * Terminate / delete those OS Article in ZB_BEST_SCHEMA_ARTIKEL_XD 
     * and ZB_BEST_SCHEMA_ART_VL_XD which have to move to another OS
     * 1. Step update or Delete until now valid OS Article Relation
     * 2. Step insert from tomorrow on valid OS Article Relation
     */
    _articleList.foreach(a => osWithCurrGroup(olsOS).foreach(b => {

        val validfrom = osModalGlue.getValidFrom(b.defId, a.art_no, a.varnr, a.gebi_nr, con)
        var validtill = osModalGlue.getValidUntil(b.defId, a.art_no, a.varnr, a.gebi_nr, con)
            
        var result = false
        
        if (DateUtil.isFutureDate(DateUtil.toSqlDate(validfrom))){
          /** Delete future Record first from Database (ZB_BEST_SCHEMA_ARTIKEL_XD, ZB_BEST_SCHEMA_ART_VL_XD) */
          osModalGlue.updateExportKz(b.defId, a.art_no, a.varnr, a.gebi_nr, mainPage.getLoggedInUserID, con)
          osModalGlue.doExportOS(b.defId, validfrom, validtill, 4,  None, con)
	      result = osModalGlue.deleteOSArtInfo(a.art_no, a.varnr, a.gebi_nr, b.defId, con)
          
          log.info("Delete BEST_SCHEMA_XD_ID " + b.defId + " ART_NR " + a.art_no + " currValidTill " + validtill )
               
        } else {
          /** Update current Record in Database (ZB_BEST_SCHEMA_ARTIKEL_XD, ZB_BEST_SCHEMA_ART_VL_XD) */
	      result = osModalGlue.updateOSArtInfo(a.art_no, a.varnr, a.gebi_nr, b.defId, mainPage.getLoggedInUserID, con)
	      osModalGlue.doExportOS(b.defId, validfrom, validtill, 3,  None, con)   
          
          log.info("update BEST_SCHEMA_XD_ID " + b.defId + " ART_NR " + a.art_no + " currValidTill " + a.validTill + " ValidTill " + DateUtil.getCurrentDate())
                
        }        
      }))

    /** overtake selected OS Articles into the new OS Scheme ZB_BEST_SCHEMA_ARTIKEL_XD and ZB_BEST_SCHEMA_ART_VL_XD */
    _articleList.foreach(a => (osgList(newOSGList).distinct).foreach(b => {
      
      val validUntilScheme = osModalGlue.getValidUntilScheme(b.defId, con)
        
      val isFuture = DateUtil.isFutureDate(validUntilScheme)
      
      if(isFuture) {
      /** Insert new assigned Articles into their new OS */
      osModalGlue.insertArticleOS( a.art_no, a.varnr, a.gebi_nr, b.defId, b.defGrpId ,mainPage.getLoggedInUserID, con)
      
      log.info(" insert b.defId " + b.defId + " b.defGrpId " + b.defGrpId )
      
      val validfromNew = osModalGlue.getValidFrom(b.defId, a.art_no, a.varnr, a.gebi_nr, con)
      val validtillNew = osModalGlue.getValidUntil(b.defId, a.art_no, a.varnr, a.gebi_nr, con)

      

      /** execute Export and inform Store. */
      osModalGlue.doExportOS(b.defId, validfromNew, validtillNew, 1,  None, con)
      } 

      }))
      
    /** complete Transaktion can be commited */
    //if(con != null && !con.getAutoCommit()) 
	//con.commit()    
    if (con != null) con.close()
      
    mainPage.onAbortOS(target)
    } 
  }
  val ajaxFctSubmitErr = { (target: AjaxRequestTarget, form : Form[_]) => log.debug("OSModalArticleSwitch - Submit Error") }
  val lnkOkSubmit = MSAjaxSubmitLink( "ok", osMoveForm, ajaxFctSubmitOk, ajaxFctSubmitErr, osMoveForm)(getMSSetSubmitLnk)
  
  /**
   * Cancel Submit Behaviour
   * 1. getMSSetCancel	-> MS Settings
   * 2. ajaxFctClick	-> Ok Handling
   * 3. ajaxFctErr		-> Err handling
   * 4. lnkCancelSubmit -> MSAjaxLink
   */
  def getMSSetCancel(): MSCompSettings = MSCompSettings(() => true )
  val ajaxFctClick = { (target: AjaxRequestTarget) => {  mainPage.onAbortOS(target,false) } }
  val ajaxFctErr = { (target: AjaxRequestTarget) => log.debug("OSModalArticleSwitch - Cancel Error") }
  val lnkCancelSubmit = MSAjaxLink("cancel", ajaxFctClick, ajaxFctErr, osMoveForm)(getMSSetCancel)

}
