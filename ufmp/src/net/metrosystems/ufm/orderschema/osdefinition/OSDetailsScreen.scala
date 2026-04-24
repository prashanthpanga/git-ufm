package net.metrosystems.ufm.orderschema.osdefinition

import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.JavaConversions.seqAsJavaList
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.markup.html.tabs.AbstractTab
import org.apache.wicket.extensions.markup.html.tabs.ITab
import org.apache.wicket.extensions.markup.html.tabs.TabbedPanel
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.model.Model
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import org.apache.wicket.Component
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.orderschema.entity.OSGlue
import net.metrosystems.ufm.orderschema.entity.OSGroupDefEntity
import net.metrosystems.ufm.orderschema.entity.OSGroupEntity
import net.metrosystems.ufm.orderschema.entity.OSStoreEntity
import net.metrosystems.ufm.orderschema.osdefinition.comp.OSArticleSearchModal
import net.metrosystems.ufm.orderschema.osdefinition.comp.OSDefinitionYellowPanel
import net.metrosystems.ufm.orderschema.osdefinition.comp.OSDetailsArticlePanel
import net.metrosystems.ufm.orderschema.osdefinition.comp.OSDetailsHeaderPanel
import net.metrosystems.ufm.orderschema.osdefinition.comp.OSModalArticleSwitch
import net.metrosystems.ufm.orderschema.osdefinition.comp.OSSchedulePanel
import net.metrosystems.ufm.orderschema.osdefinition.entity.OSDefinitionFilterEntity
import net.metrosystems.ufm.orderschema.osdefinition.entity.OsDetailsArticleEntity
import net.metrosystems.ufm.orderschema.osgroupmaintenance.OSGroupScreen
import net.metrosystems.ufm.orderschema.osstoregroupmaintenance.entity.OSMaintenanceGroupGlue
import net.metrosystems.ufm.projectarticle.ProjectArtScreen
import net.metrosystems.base.web.RootAppConstants

class OSDetailsScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {
  def pageCaption(): String = { getKeyVal("mainmenu_orderscheme") }

  val MODE_NEW = "NEW"
  val MODE_EDIT = "EDIT"
  val MODE_DISPLAY = "DISPLAY"
  
  var tranEnd = ""
  
  val session = getSession().asInstanceOf[RootSession]
  var btnPanel: OSDetailsButtonPanel = null
  var isCurrentDt = false
  var isEmptyImageVisible = false
  var isDetailsBlockVisible = true
  var filterImg = false
  val osGlue = new OSGlue()
  val osmGroupGlue = new OSMaintenanceGroupGlue(getLoggedInUserID)

  var selGroup: OSGroupEntity = _
  var osGroups = List[OSGroupEntity]()
  var osStoreGroups: List[OSGroupDefEntity] = List()

  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat
  val storeMD = RootApp.proxyMD.getStoreInfoMap()

  val rtSession = getSession().asInstanceOf[RootSession]
  val isAdminUser = rtSession.isAdminUser
  val isArticleAvailable = pageParameters.get("artnr").isEmpty()
  val closedStores=osGlue.getMaintainenceStores

  /* Filter -- Yello Panel */
  var yelPanel: OSDefinitionYellowPanel = null
  def yellowPanel = getYellowPanel
  /* To make the Yellow panel call singleton */
  def getYellowPanel(): OSDefinitionYellowPanel = {
    if (yelPanel == null) {
      yelPanel = new OSDefinitionYellowPanel("yellowPanel", pageParam, this)
    }
    yelPanel
  }
  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png")) {
    override protected def onConfigure() = {
      super.onConfigure()
      setVisibilityAllowed(isEmptyImageVisible)
    }
  }
  this.add(img)

  def content(): String = { "OSStoreScreen" }

  var selectedPanel: Panel = null

  /* Button panel*/
  def buttonPanel = getButtonPanel

  /* To make the button panel call singleton */
  def getButtonPanel(): OSDetailsButtonPanel = {
    if (btnPanel == null) { btnPanel = new OSDetailsButtonPanel("buttonPanel", this) }
    btnPanel
  }

  /**
   * To respond on button panel save button
   */
  def onSaveClick(target: AjaxRequestTarget) {
    if (selectedPanel.isInstanceOf[OSDetailsArticlePanel]) {
      var orgPanel = selectedPanel.asInstanceOf[OSDetailsArticlePanel]
      orgPanel.onSaveClick(target)
    } else if (selectedPanel.isInstanceOf[OSSchedulePanel]) {
      /* Do required functionality here */
    }
  } //end of save click

  /**
   * To respond on button panel save button
   */
  def onDeleteClick(target: AjaxRequestTarget) {
    if (selectedPanel.isInstanceOf[OSDetailsArticlePanel]) {
      var orgPanel = selectedPanel.asInstanceOf[OSDetailsArticlePanel]
      orgPanel.onDeleteClick(target)
    } else if (selectedPanel.isInstanceOf[OSSchedulePanel]) {
      /* Do required functionality here */
    }
  } //end of save click

  /* The lazy val is initialized on demand when first time they are used.
   * The pageParam variable calls determinePageParam method to set all the 
   * parameters that are needed. If determinePageParam is defined as variable 
   * it will not be available to pass it to yellow panel so it is defined as a method */
  lazy val pageParam = determinePageParam

  def determinePageParam = {
    var artFilterEntityOpt: Option[OSDefinitionFilterEntity] = None
    if (isArtTermAvailable) {
      val artNr = pageParameters.get("artnr").toString().toInt
      val varNr = pageParameters.get("varnr").toString().toInt
      val gebiNr = pageParameters.get("gebinr").toString().toInt
      val eksg = pageParameters.get("eksg").toString()
      val paramPUAR = pageParameters.get("paramPuar").toString()
      val paramProName = pageParameters.get("paramProName").toString()
      val paramProId = pageParameters.get("paramProId").toString()
      val paramIbc = pageParameters.get("paramIbc").toString()
      val paramSgNr = pageParameters.get("paramSgNr").toString()
      val paramArtNos = pageParameters.get("paramAaArtNos").toString()
      val paramArtDesc = pageParameters.get("paramAaArtDesc").toString()

      artFilterEntityOpt = new OSGlue().getOSForArticle(ArtVarGeb(artNr, varNr, gebiNr))
      if (artFilterEntityOpt == None) {
        val osgPageParams = new PageParameters()
        osgPageParams.set("artnr", artNr); osgPageParams.set("varnr", varNr); osgPageParams.set("gebinr", gebiNr)
        osgPageParams.set("paramPUAR", paramPUAR);
        osgPageParams.set("paramValidFrom", session.dateFormat format (DateUtil.getNextDayDate()))
        osgPageParams.set("paramProName", paramProName);
        osgPageParams.set("paramProId", paramProId);
        osgPageParams.set("paramSgNr", paramSgNr)
        osgPageParams.set("paramAaArtNos", paramArtNos);
        osgPageParams.set("paramAaArtDesc", paramArtDesc);
        setResponsePage(classOf[OSGroupScreen], osgPageParams)
      } else {
        val artFilterEntiry = artFilterEntityOpt.get
        pageParameters.set("paramPUAR", artFilterEntiry.puar)
        pageParameters.set("paramValidFrom", dateFormat.format(artFilterEntiry.validFrom))
        pageParameters.set("paramGroupId", artFilterEntiry.groupId)
        pageParameters.set("paramGroupName", artFilterEntiry.groupName)
        pageParameters.set("paramDefId", artFilterEntiry.defId)
        pageParameters.set("paramDefName", artFilterEntiry.defName)
        pageParameters.set("paramDefValidFrom", artFilterEntiry.defValidFrom)
        pageParameters.set("paramDefRowId", artFilterEntiry.rowId)
        pageParameters.set("paramDefNoHolidayShift", artFilterEntiry.noHolidayShift)


        /* Set the valid till date by formatting in the required dt format */
        if (artFilterEntiry.defValidTill == null || artFilterEntiry.defValidTill.trim().equals("")) {
          pageParameters.set("paramDefValidTill", "")
        } else {
          val defTillDate = dateFormat.parse(artFilterEntiry.defValidTill)
          pageParameters.set("paramDefValidTill", if (DateUtil.isInfiniteUtilDate(defTillDate)) "" else dateFormat.format(defTillDate))
        } //end of null or empty check.

        pageParameters.set("isFromfilter", "true")
        if (btnPanel != null) btnPanel.setAAVisible(true)
      }
    }

    if (rootPageParameters.getValues("paramValidFrom").isEmpty() && artFilterEntityOpt == None) {
      /* Launching from menu Item */
      /* Initial values (puar and valid from) assigned to Order Schema */

      val selOSDPuarOpt = session.capture.get(session.osd_sel_puar)
      val selPuarOpt = session.capture.get(session.sel_puar)
      val selPuar = if(selPuarOpt != None) selPuarOpt.get.toString.toInt else session.getEksg()
      rootPageParameters.set("paramPUAR", if (selOSDPuarOpt != None) selOSDPuarOpt.get else selPuar)

      if (selOSDPuarOpt == None) session.capture.put(session.osd_sel_puar, selPuar)

      if (rootPageParameters.getValues("paramValidFrom").isEmpty()) rootPageParameters.set("paramValidFrom", dateFormat.format(DateUtil.getNextDayDate()))

      val selPuarStrValue = rootPageParameters.get("paramPUAR")
      val existPuar = if (selPuarStrValue.isNull()) selPuar else (selPuarStrValue.toString().toInt)

      osGroups = getEntityData(selPuar, DateUtil.getNextDayDate())
      if (osGroups.size > 0) {
        val selOSGroupOpt = session.capture.get(session.osd_sel_group)
        if (selOSGroupOpt != None && osGroups.filter(_.name.equals(selOSGroupOpt.get.toString)).size > 0) {
          selGroup = osGroups.filter(_.name.equals(selOSGroupOpt.get.toString)).head
        } else {
          selGroup = osGroups.head
        }
        session.capture.put(session.osd_sel_group, selGroup.name)
        selGroup.puar=existPuar
        rootPageParameters.set("paramGroupId", selGroup._id.get)
        rootPageParameters.set("paramGroupName", selGroup.name)
        rootPageParameters.set("paramPUAR", selPuar)

        val lbDefs = selGroup.lbDefs
        if (lbDefs.size > 0) {

          var definition: OSGroupDefEntity = lbDefs(0)
          /* Get the selected def if any */
          val selOSGrpDefOpt = session.capture.get(session.osd_sel_grp_def)
          if (selOSGrpDefOpt != None) {
            var selOsdId = selOSGrpDefOpt.get.asInstanceOf[Int]
            val selDefLi = lbDefs.filter(_._id.get == selOsdId)
            if (selDefLi.size > 0) definition = selDefLi.head
          }

          rootPageParameters.set("paramDefId", definition._id.get)
          rootPageParameters.set("paramDefName", if (definition.comment == null) "" else definition.comment)
          rootPageParameters.set("paramDefValidFrom", dateFormat.format(definition.validFrom))
          rootPageParameters.set("paramDefValidTill", if (definition.validTill == null) "" else dateFormat.format(definition.validTill))
          rootPageParameters.set("paramDefRowId", definition.rowId)
          rootPageParameters.set("paramDefNoHolidayShift", definition.NoholidayShift)


          /* Capture the selected definition ID */
          selGroup.selectedDefID_=(definition._id)

          log.debug(definition._validFrom + "" + dateFormat.format(definition.validFrom))
        } //end of size check.

        /* Article search related parameters */
        rootPageParameters.set("paramSearchArtNos", "")
        rootPageParameters.set("paramSearchArtDecs", "")
        rootPageParameters.set("paramSearchVarNos", "")
      } //end of size check.
      log.debug("created rootPageParameters: " + rootPageParameters)

      rootPageParameters
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)

      val selPuarStrValue = rootPageParameters.get("paramPUAR")
      session.capture.put(session.osd_sel_puar, if (selPuarStrValue.isNull()) session.getEksg() else (selPuarStrValue.toString().toInt))

      session.capture.put(session.sel_puar, if (selPuarStrValue.isNull()) session.getEksg() else (selPuarStrValue.toString().toInt))
      log.debug("rootPageParameters.get(paramGroupName).toString():" + rootPageParameters.get("paramGroupName").toString())
      val selOSGNameStrVal = rootPageParameters.get("paramGroupName")
      if (!selOSGNameStrVal.isNull() && !selOSGNameStrVal.isEmpty())
        session.capture.put(session.osd_sel_group, rootPageParameters.get("paramGroupName").toString())

      rootPageParameters
    } //end of determinePageParam

    /* To know whether the selected validFrom date is todays date or not */
    isCurrentDt = (DateUtil.isCurrentDate(if (pageParameters.get("paramValidFrom").toString == null || pageParameters.get("paramValidFrom").toString == "") DateUtil.getNextDayDate()
    else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramValidFrom").toString)))

    rootPageParameters
  } //end of determinePageParam

  /*def determinePageParam = {
      var artFilterEntityOpt: Option[OSDefinitionFilterEntity] = None
      if (isArtTermAvailable) {
        val artNr = pageParameters.get("artnr").toString().toInt
        val varNr = pageParameters.get("varnr").toString().toInt
        val gebiNr = pageParameters.get("gebinr").toString().toInt
        artFilterEntityOpt = new OSGlue().getOSForArticle(ArtVarGeb(artNr, varNr, gebiNr))
        if (artFilterEntityOpt == None) {          
          val osgPageParams = new PageParameters()
          osgPageParams.set("artnr", artNr); osgPageParams.set("varnr", varNr); osgPageParams.set("gebinr", gebiNr)
          setResponsePage(classOf[OSGroupScreen], osgPageParams)
        } else {
          val artFilterEntiry = artFilterEntityOpt.get
          pageParameters.set("paramPUAR", artFilterEntiry.puar)
          pageParameters.set("paramValidFrom", dateFormat.format(artFilterEntiry.validFrom))
          pageParameters.set("paramGroupId", artFilterEntiry.groupId)
          pageParameters.set("paramGroupName", artFilterEntiry.groupName)
          pageParameters.set("paramDefId", artFilterEntiry.defId)
          pageParameters.set("paramDefName", artFilterEntiry.defName)
          pageParameters.set("paramDefValidFrom", artFilterEntiry.defValidFrom)
          pageParameters.set("paramDefRowId", artFilterEntiry.rowId)

           Set the valid till date by formatting in the required dt format 
          if (artFilterEntiry.defValidTill == null || artFilterEntiry.defValidTill.trim().equals("")) {
            pageParameters.set("paramDefValidTill", "") 
          } else {
            val defTillDate = dateFormat.parse(artFilterEntiry.defValidTill)
            pageParameters.set("paramDefValidTill", if (DateUtil.isInfiniteUtilDate(defTillDate)) "" else dateFormat.format(defTillDate))
          }//end of null or empty check.
          
          pageParameters.set("isFromfilter", "true")
          if(btnPanel != null) btnPanel.setAAVisible(true)
        }
      }    
   
    if (rootPageParameters.getValues("paramValidFrom").isEmpty() && artFilterEntityOpt == None) {
       Launching from menu Item                  
       Initial values (puar and valid from) assigned to Order Schema 
      
       Set the puar from seesion if exists other wise user puar will set it 
      val selPuarOpt = session.capture.get(session.sel_puar)
      rootPageParameters.set("paramPUAR", if(selPuarOpt != None) selPuarOpt.get else session.getEksg()); session.capture.put(session.sel_puar, session.getEksg())
      
      if(rootPageParameters.getValues("paramValidFrom").isEmpty()) rootPageParameters.set("paramValidFrom", dateFormat.format(DateUtil.getNextDayDate()))
      
      val selPuarStrValue = rootPageParameters.get("paramPUAR")
      val existPuar = if (selPuarStrValue.isNull()) session.getEksg else  (selPuarStrValue.toString().toInt)
      
      osGroups = getEntityData(existPuar, DateUtil.getNextDayDate())
      if(osGroups.size > 0) {
        val selOSGroupOpt = session.capture.get(session.osd_sel_group)
        if(selOSGroupOpt != None && osGroups.filter(_.name.equals(selOSGroupOpt.get.toString)).size > 0) {
          selGroup = osGroups.filter(_.name.equals(selOSGroupOpt.get.toString)).head 
        } else {
          selGroup = osGroups.head
        }
    	session.capture.put(session.osd_sel_group, selGroup.name)
    	
    	rootPageParameters.set("paramGroupId",   selGroup._id.get)
    	rootPageParameters.set("paramGroupName", selGroup.name)
    	    	
    	val lbDefs = selGroup.lbDefs
    	if(lbDefs.size > 0) {

    	  var definition:OSGroupDefEntity = lbDefs(0) 
    	   Get the selected def if any 
          val selOSGrpDefOpt = session.capture.get(session.osd_sel_grp_def)
          if (selOSGrpDefOpt != None) {
            var selOsdId = selOSGrpDefOpt.get.asInstanceOf[Int]
            val selDefLi = lbDefs.filter(_._id.get ==  selOsdId)
            if(selDefLi.size > 0) definition = selDefLi.head
          } 
             
          rootPageParameters.set("paramDefId",     definition._id.get)  
          rootPageParameters.set("paramDefName", if(definition.comment == null) "" else definition.comment)
    	  rootPageParameters.set("paramDefValidFrom",  dateFormat.format(definition.validFrom))
    	  rootPageParameters.set("paramDefValidTill",  if(definition.validTill == null) "" else dateFormat.format(definition.validTill))
          rootPageParameters.set("paramDefRowId",     definition.rowId)
          
    	   Capture the selected definition ID 
    	  selGroup.selectedDefID_=(definition._id)
    	  
    	  log.debug(definition._validFrom + "" + dateFormat.format(definition.validFrom))
    	}//end of size check.
    	
    	 Article search related parameters 
        rootPageParameters.set("paramSearchArtNos", "")
        rootPageParameters.set("paramSearchArtDecs","")
        rootPageParameters.set("paramSearchVarNos", "")
      }//end of size check.
      log.debug("created rootPageParameters: " + rootPageParameters)
      
      rootPageParameters      
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)   
      
       Put the selected puar into the sesion, if exists other wise user puar will put into the seesion as selected one 
      val selPuarStrValue = rootPageParameters.get("paramPUAR")
      session.capture.put(session.sel_puar, if (selPuarStrValue.isNull()) session.getEksg else  (selPuarStrValue.toString().toInt))
      
      log.debug("rootPageParameters.get(paramGroupName).toString():" + rootPageParameters.get("paramGroupName").toString())
      val selOSGNameStrVal = rootPageParameters.get("paramGroupName")
      if(!selOSGNameStrVal.isNull() && !selOSGNameStrVal.isEmpty())
          session.capture.put(session.osd_sel_group, rootPageParameters.get("paramGroupName").toString())

      rootPageParameters
    }   
    
     To know whether the selected validFrom date is todays date or not 
    isCurrentDt = (DateUtil.isCurrentDate(if (pageParameters.get("paramValidFrom").toString == null || pageParameters.get("paramValidFrom").toString == "") DateUtil.getNextDayDate()
      else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramValidFrom").toString))) 
    
    rootPageParameters
  }*/ //end of determinePageParam

  def isArtTermAvailable() = !pageParameters.get("artnr").isEmpty()

  /**
   * To get the StockAssignSelectedEntity, with the selected values in the set filter dialog
   */
  var isFromPoject: String = null 
  
  def getSelFilterEntity(isMandatory: Boolean = false): OSDefinitionFilterEntity = {
    var entity: OSDefinitionFilterEntity = null
    try {
     isFromPoject = pageParameters.get("isFromPoject").toString 
      val isFromFilter = pageParameters.get("isFromfilter").toString
      if ((isFromFilter != null && isFromFilter.equals("true")) || isMandatory) {
        val selPuar = pageParameters.get("paramPUAR").toString().toInt
        val selValidFrom = {
          if (pageParameters.get("paramValidFrom").toString == null || pageParameters.get("paramValidFrom").toString == "") DateUtil.getNextDayDate()
          else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramValidFrom").toString)
        }
        val selGroupId = pageParameters.get("paramGroupId").toString().toInt
        val selGroupName = pageParameters.get("paramGroupName").toString()

        val selDefId = pageParameters.get("paramDefId").toString().toInt
        val setDefName = if (pageParameters.get("paramDefName") == null) "" else pageParameters.get("paramDefName").toString
        val setDefValidFrom = pageParameters.get("paramDefValidFrom").toString()
        val setDefValidTill = if (pageParameters.get("paramDefValidTill") == null) "" else pageParameters.get("paramDefValidTill").toString
        val selDefRowId = pageParameters.get("paramDefRowId").toString().toInt
        val selDefNoHolidayShift = pageParameters.get("paramDefNoHolidayShift").toBoolean()
        
        tranEnd = pageParameters.get("tranEnd").toString()
        
        /* Article search parameters */
       
        log.debug("" + pageParameters.get("paramSearchArtNos"))
        log.debug(".toString:" + pageParameters.get("paramSearchArtNos").toString)

        val searchArtNos = if (pageParameters.get("paramSearchArtNos").isNull()) "" else pageParameters.get("paramSearchArtNos").toString
        val searchArtDescs = if (pageParameters.get("paramSearchArtDecs") isNull ()) "" else pageParameters.get("paramSearchArtDecs").toString
        val searchVarNos = if (pageParameters.get("paramSearchVarNos").isNull()) "" else pageParameters.get("paramSearchVarNos").toString

        entity = OSDefinitionFilterEntity(selPuar, selValidFrom, selGroupId, selGroupName, selDefId, setDefName, setDefValidFrom, setDefValidTill, selDefRowId)
        entity.noHolidayShift_=(selDefNoHolidayShift)
        entity.artNrs_=(searchArtNos); entity.artDecs_=(searchArtDescs); entity.varNrs_=(searchVarNos);

        filterImg = entity.isArticleFilterSelected()
        
        /** setting the selected puar and assortment into rootsession */
        rootSession.capture.put(rootSession.sel_puar, selPuar.toInt)
      } //end of filter from check.
    } catch {
      case e: Exception => log.debug("getSelFilterEntity failed:" ,e);
    } //end of try

    entity
  } //end of getSelFilterEntity

  val mainPage = this
  var articleResultList: List[OsDetailsArticleEntity] = null

  //Start of detailsBlock
  val detailsBlock = new WebMarkupContainer("detailsBlock") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDetailsBlockVisible)
    }
  }
  detailsBlock.setOutputMarkupId(true)
  detailsBlock.setOutputMarkupPlaceholderTag(true)

  /* Prepare the header param entity based on */
  var headerParam = OSDefinitionFilterEntity(yellowPanel.vPuar.toInt, dateFormat.parse(yellowPanel.vValidFrom),
    if (yellowPanel.vGroupId == null || yellowPanel.vGroupId.trim.equals("")) -1 else yellowPanel.vGroupId.toInt,
    if (yellowPanel.vGroupName == null) "" else yellowPanel.vGroupName,
    if (yellowPanel.vDefId == null || yellowPanel.vDefId.trim.equals("")) -1 else yellowPanel.vDefId.toInt,
    if (yellowPanel.vDefName == null) "" else yellowPanel.vDefName,
    yellowPanel.vDefValidFrom, if (yellowPanel.vDefValidTill == null) "" else yellowPanel.vDefValidTill,
    if (yellowPanel.vDefRowId != null) yellowPanel.vDefRowId.toInt else -1)
    headerParam.noHolidayShift_=(if (yellowPanel.vDefNoHolidayShift == null || yellowPanel.vDefNoHolidayShift.trim.equals("")) false else yellowPanel.vDefNoHolidayShift.toBoolean)
yellowPanel


  val headerPanel = new OSDetailsHeaderPanel("GroupSwitcher", headerParam, OSDetailsScreen.this)
  detailsBlock add headerPanel

  val tabbedPane = new TabbedPanel("tabs", getTabs)
  detailsBlock add tabbedPane
  add(detailsBlock)
  //End detailsBlock

  /**
   * To get the list of tabs for TabbedPane
   */
  def getTabs(): List[ITab] = {
    var tabList: List[ITab] = null
    try {
      val tab1: AbstractTab = (new AbstractTab(new Model(getKeyVal("tabArticleSelection"))) {
        override def getPanel(panelId: String) = {

          if (selectedPanel != null && selectedPanel.isInstanceOf[OSSchedulePanel]) {
            (selectedPanel.asInstanceOf[OSSchedulePanel]).resetCalendar()
          }

          selectedPanel = OSDetailsArticlePanel(panelId, mainPage);
          selectedPanel
        }
      })

      val tab2: AbstractTab = (new AbstractTab(new Model(getKeyVal("tabOSSchedule"))) {
        override def getPanel(panelId: String) = {
          selectedPanel = new OSSchedulePanel(panelId, OSDetailsScreen.this)
          selectedPanel
        }
      })

      tabList = List(tab1, tab2)
    } catch {
      case e: Throwable => log.error("GeneralParameter tab panel loading is failed" ,e)
    }

    tabList
  } //end of getTabs

  var modalform = new Form("modalform") {}
  var modal = new MSModalWindow("modalsearch")
  var artSearch = new OSArticleSearchModal(modal.getContentId(), modal, mainPage)
  modal.setInitialWidth(900)
  modal.setInitialHeight(600)
  modal.setContent(artSearch)

  modalform add modal
  mainPage.add(modalform)

  def openModalSearch(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)
    /*
     * The Reason for:
     * 		target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }

  def onAbortSearch = (target: AjaxRequestTarget) => {
    log.debug("...called onAbort")
    target.add(getPage())
    modal.close(target)
  }

  val osmoveform = new Form("osmoveform") {}
  mainPage add osmoveform
  var osmodal = new MSModalWindow("modalos")
  osmoveform add osmodal

  def openModalOS(target: AjaxRequestTarget) {
    var osChange = new OSModalArticleSwitch(osmodal.getContentId(), osmodal, mainPage)
    osmodal.setContent(osChange)
    target.focusComponent(osChange)
    /*
	     * The Reason for:
	     * 		target.append.....
	     * is to avoid the Warning "Do you want to navigate away from this page"
	     * Which opens up upon reloading the current page with a modal dialog open
	     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
	     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    osmodal.show(target)
  }

  def onAbortOS (target: AjaxRequestTarget, isOK: Boolean = true) = {
    log.trace("...called onAbort")
    target.add(getPage())
    mainPage.doRefresh(target)
    osmodal.close(target)
    if(isOK){
          showInfoMsg(mainPage.getKeyVal("osArticleMoved"), target)
    }

  }
  /* Get the entity data */
  def getEntityData(puar: Int, validFrom: Date): List[OSGroupEntity] = {
    var liResult: List[OSGroupEntity] = List()
    try {
      log.debug(" Input params, puar:" + puar + " validFrom:" + mainPage.yellowPanel.vValidFrom)
      liResult = osGlue.loadAllOSGorups(puar, DateUtil.toSqlDate(validFrom), false)
      log.debug("No of fetched items:" + liResult.size)
    } catch {
      case e: Exception => log.error("getEntity data for OSArticle is faild:" ,e)
    }

    val osGlueParam = new OSGlue(filterDate = Option(validFrom))
    liResult.foreach(_.osGlue_=(osGlueParam))

    liResult
  } //end of getEntityData

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.trace("entering onInitialize()")
    super.onInitialize()
    osStoreGroups = osmGroupGlue.loadGroups

    var filterEnty = getSelFilterEntity()
    if (filterEnty != null && (osGroups == null || osGroups.size == 0)) {
      osGroups = getEntityData(filterEnty.puar, filterEnty.validFrom)
      if (osGroups == null || osGroups.size == 0) selGroup = null
    }

    /* Capture the selected in the filter group */
    if (osGroups != null && osGroups.size > 0 && filterEnty != null) {
      var filterGroup = osGroups.filter(_._id.get == filterEnty.groupId)
      if (filterGroup.size > 0) {
        selGroup = filterGroup.head

        //--------   
        log.debug("selGroup.name:" + selGroup.name)
        session.capture.put(session.osd_sel_group, selGroup.name)
        //--------   

        selGroup.selectedDefID_=(Some(filterEnty.defId))
      } else selGroup = null
    }

    /* To set the visibility of empty screen */
    isEmptyImageVisible = !isDataExists
    isDetailsBlockVisible = isDataExists

    log.trace("leaving onInitialize()")
    if(tranEnd !="" || tranEnd !=null){
    log.info(s"${tranEnd} submitparameters: " + pageParameters)
    pageParameters.remove("tranBegin", RootAppConstants.TRANS_BEGIN)
    }
  } //end of onInitialize

  /**
   * To know whether the data exists for not, for puar and valid from.
   * If no OSGroups then this method returns false other wise true
   */
  def isDataExists: Boolean = if (osGroups != null && osGroups.size() > 0) true else false

  def getTempHeadParam: OSDefinitionFilterEntity = {
    var headerParam = OSDefinitionFilterEntity(-1, DateUtil.getCurrentDate(), -1, "group name",
      2, "Next name", yellowPanel.vValidFrom, yellowPanel.vValidFrom, 0)
    headerParam
  }

  /**
   * To reload the articles with new list of artil
   */
  def reloadData(osgDefEnty: OSGroupDefEntity, target: AjaxRequestTarget): OSDefinitionFilterEntity = {
    var headerParam: OSDefinitionFilterEntity = null
    try {
      headerParam = OSDefinitionFilterEntity(selGroup.puar_id.get, DateUtil.getNextDayDate(), selGroup._id.get, selGroup.name,
        osgDefEnty._id.get, osgDefEnty._comment, dateFormat.format(osgDefEnty._validFrom),
        if (osgDefEnty._validTill != null) dateFormat.format(osgDefEnty._validTill) else "", osgDefEnty.rowId)
       headerParam.noHolidayShift_=(osgDefEnty.NoholidayShift)
      
      if (selectedPanel.isInstanceOf[OSDetailsArticlePanel]) {
        selectedPanel.asInstanceOf[OSDetailsArticlePanel].reloadArticles(osgDefEnty.osArticles, target)
      } else if (selectedPanel.isInstanceOf[OSSchedulePanel]) {
        val lbStEnty = new ListBuffer[OSStoreEntity](); lbStEnty.appendAll(osgDefEnty.osStores);
        if (DateUtil.isFutureDate(osgDefEnty.validFrom)) //QC 18304
          selectedPanel.asInstanceOf[OSSchedulePanel].osCalendar.selDateofWeek = osgDefEnty.validFrom
        selectedPanel.asInstanceOf[OSSchedulePanel].reloadSchedule(lbStEnty, target)
      }
    } catch {
      case e: Throwable => log.error("ReloadData failed: " ,e)
    }
    headerParam
  } //end of reloadArticles

  /**
   * To reload the articles with new list of article
   */
  def doRefresh(target: AjaxRequestTarget): Unit = {
    try {
      removeMsg(target)
      if (selectedPanel.isInstanceOf[OSDetailsArticlePanel]) {
        selectedPanel.asInstanceOf[OSDetailsArticlePanel].doRefresh(target)
      } else if (selectedPanel.isInstanceOf[OSSchedulePanel]) {
        selectedPanel.asInstanceOf[OSSchedulePanel].doRefresh(target)
      }
    } catch {
      case e: Throwable => log.error("Refresh data failed: " ,e)
    }
  } //end of doRefresh

  /**
   * This method is used to call assortment article.
   *
   */
  /*def callAssortmentArticle() = {
    val appUrl = session.appURL
    val legacyUrl = appUrl.substring(0, appUrl.indexOf("/new"))
    val menu = "mainmenu_projectarticlexd"
    val url = legacyUrl + "/new.do?menu=" + menu + "&locale=" + session.getLocale().toString()
    log.debug("calling Suppl Communication with following URL: " + url)
    getRequestCycle().scheduleRequestHandlerAfterCurrent(new RedirectRequestHandler(url))    
  }*/

  def callAssortmentArticle() = {
    var submitParameters: PageParameters = new PageParameters
    submitParameters.set("artnr", rootPageParameters.get("artnr"))
    submitParameters.set("varnr", rootPageParameters.get("varnr"))
    submitParameters.set("gebinr", rootPageParameters.get("gebinr"))
    submitParameters.set("paramPuar", rootPageParameters.get("paramPUAR"))
    submitParameters.set("paramProName", rootPageParameters.get("paramProName"))
    submitParameters.set("paramProId", rootPageParameters.get("paramProId"))
    submitParameters.set("paramIbc", rootPageParameters.get("paramIbc"))
    submitParameters.set("paramSgNr", if (rootPageParameters.get("paramSgNr").isNull()) "" else rootPageParameters.get("paramSgNr"))
    submitParameters.set("paramAaArtNos", if (rootPageParameters.get("paramAaArtNos").isNull()) "" else rootPageParameters.get("paramAaArtNos"))
    submitParameters.set("paramAaArtDesc", if (rootPageParameters.get("paramAaArtDesc").isNull()) "" else rootPageParameters.get("paramAaArtDesc"))
    submitParameters.set("isFromOrdSchema", "true")
    submitParameters.set("isFromPoject", isFromPoject) 
    //To differentiate whether it is from main screen or from filter 
    log.info("submitparameter for Project article: " + submitParameters)
    setResponsePage(classOf[ProjectArtScreen], submitParameters)
  }

  /**
   * To know whether the selected tab is article or schedule tab.
   */
  def isArticleTabSelected(): Boolean = { if (selectedPanel.isInstanceOf[OSDetailsArticlePanel]) true else false }
}