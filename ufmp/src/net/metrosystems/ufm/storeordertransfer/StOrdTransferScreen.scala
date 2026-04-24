package net.metrosystems.ufm.storeordertransfer

import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.storeordertransfer.comp.{ StOrdTransPanel, StOrdTransYellowPanel }
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.util.UFMLogger.log
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.resource.ContextRelativeResource
import org.apache.wicket.model.Model
import net.metrosystems.ufm.storeordertransfer.entity.{ StOrdTransEntity, StrOrdTransFilterEntity, StOrdTransGlue }
import java.util.Date
import org.apache.wicket.markup.html.panel.EmptyPanel
import net.metrosystems.base.util.DateUtil
import java.sql.SQLException
import net.metrosystems.ufm.storeordertransfer.comp.StOrdTransButtonPanel
import net.metrosystems.ufm.common.user.UserEntity

/**
 * Main screen for StOrdTransferScreen, based on the selected or initial information the data  will be loaded.
 */
class StOrdTransferScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  log.debug("creating StoreOrderTransferScreen")
  def pageCaption: String = { "Store Order Transfer" }
  def content(): String = { "Store Order Transfer Screen" }

  /** Variables which will be used in onConfigure */
  var isOrdBlockVisible = false

  var tempFltrEnty: StrOrdTransFilterEntity = null
  var sotGlue: StOrdTransGlue = null

  /** Filter -- Yellow Panel */
  def yellowPanel = getYellowPanel

  var yelPanel: StOrdTransYellowPanel = null

  /**
   * To make the Yellow panel call singleton
   */
  def getYellowPanel(): StOrdTransYellowPanel = {
    if (yelPanel == null) { yelPanel = new StOrdTransYellowPanel("yellowPanel", pageParam, this) }
    yelPanel
  }
  /** Button panel*/
  var btnPanel: StOrdTransButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: StOrdTransButtonPanel = {
    if (btnPanel == null) { btnPanel = new StOrdTransButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel

  /** Empty Image*/
  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  //img.setVisible(false)
  add(img)
  
  var puarList1 = ListBuffer[String]()
   /** Prepare the PUAR List */
  for (pa <- rootSession.userAssortments) {
    puarList1.append(pa.puar.toString)
  } //end of PUAR list


  /**
   * The lazy val is initialized on demand when first time they are used.
   * The pageParam variable calls loadPageParams method to set all the
   * parameters that are needed for Store Order Transfer. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method.
   */
  lazy val pageParam = loadPageParams

  def loadPageParams = {
    if (rootPageParameters.getValues("paramPUAR").isEmpty()) {
      rootPageParameters.set("paramSL", RootApp.vl)
      rootPageParameters.set("paramPUAR", if(isAdminOrSCRole(rootSession.userRoles) && !puarList1.isEmpty ) puarList1.head else rootSession.getEksg())
      rootPageParameters.set("paramOrdDay", rootSession.dateFormat format (DateUtil.today))
      log.debug("created rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)
      rootPageParameters
    }

    rootPageParameters
  } //end of loadPageParams

  /** Create an empty list and then re-assign the list with doInitialiye method*/
  var lbSOTList = ListBuffer[StOrdTransEntity]()

  /** Main WebMarkup Container */
  val sotWmc = new WebMarkupContainer("sotWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isOrdBlockVisible)
    }
  } //end of store order transfer block wmc def   
  sotWmc.setOutputMarkupId(true)
  sotWmc.setOutputMarkupPlaceholderTag(true)
  add(sotWmc)

  /**
   * To get the StrOrdTransFilterEntity, with the selected values in the set filter dialog
   */
  def getSelFilterEntity(): StrOrdTransFilterEntity = {
    var entity: StrOrdTransFilterEntity = null
    val isFromFilter = pageParameters.get("isFromfilter").toString
    log.debug("isFromFilter:" + isFromFilter)
    if (isFromFilter == null) {
      //set the initially data
      pageParam
      /** main filter criteria */
      val paramPUAR = rootPageParameters.get("paramPUAR").toString()
      val paramSL = rootPageParameters.get("paramSL").toString()
      val paramOrdDay = DateUtil.dateFormat.parse(rootPageParameters.get("paramOrdDay").toString())
      /** Create the Initial criteria */
      entity = StrOrdTransFilterEntity(paramSL, paramPUAR, paramOrdDay)
      log.debug("Initial Filter Criteria:" + entity)
    }
    if (isFromFilter != null && isFromFilter.equals("true")) {
      var paramOrdDay: Date = null
      /** main filter criteria */
      var paramPUAR = pageParameters.get("paramPUAR").toString()
      var paramSL = pageParameters.get("paramSL").toString()
      if (pageParameters.get("paramOrdDay").toString().trim().equals("")) paramOrdDay = null
      else paramOrdDay = DateUtil.dateFormat.parse(pageParameters.get("paramOrdDay").toString())
      /** Create the selected criteria, with selected information */
      entity = StrOrdTransFilterEntity(paramSL, paramPUAR, paramOrdDay)
      log.debug("Selected Filter Criteria:" + entity)
    }
     entity
  } //end of getSelFilterEntity

  val selFLEnty = getSelFilterEntity
  
  /**Load the information form database*/
  getSelFlEntyInfo

  def getSelFlEntyInfo(): Unit = {
    if (selFLEnty != null) {
      try {
        lbSOTList = getSOTGlue.getAllStoresInfo(selFLEnty.puar)
      } catch {
        case sqlE: SQLException => {
          log.error("Load all store order transfer failed:" ,sqlE)
        }
        case e: Exception => {
          log.error("Load all store order transfer failed:" ,e)
          showMsg("Store Order Trasnfer loading failed...", "error")
        }
      }
    }
  }

  var sotPanel: StOrdTransPanel = getStOrdTransPanel

  def getStOrdTransPanel: StOrdTransPanel = {
    if (lbSOTList != null && !lbSOTList.isEmpty) {
      sotPanel = new StOrdTransPanel("sotpanel", lbSOTList.toList, this)
      sotWmc.add(sotPanel)
    }
    sotPanel
  } //end of getStOrdTransPanel

  /** Set the visibility based on result taken */
  setVisibilityStatus

  /**
   * To refresh/sync the data with DB
   */
  def doRefresh(target: AjaxRequestTarget, isRefresh: Boolean = false, isEdit: Boolean = false) = {
    log.info("Store Order Transfer doRefresh() called......")
    lbSOTList.clear
    lbSOTList.++=(getSOTGlue.getAllStoresInfo(selFLEnty.puar))
    if (lbSOTList.size > 0) {
      sotPanel.masterList = Nil
      sotPanel.masterList.++=(lbSOTList)
      sotPanel.sortingEntites
      target add sotPanel.mainwmc
    }

  } //end of doRefresh

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (lbSOTList.size == 0) {
      this.isOrdBlockVisible = false
      img.setVisible(true)
    } else {
      this.isOrdBlockVisible = true
      img.setVisible(false)
    }
  } //end of setVisibilityStatus 

  /**create Glue object with selected filter entity*/
  def getSOTGlue = {
    if (sotGlue == null) sotGlue = new StOrdTransGlue(selFLEnty)
    sotGlue
  } //end of getSOTGlue

  def showMsg(msg: String, msgType: String): Unit = {
    msgType match {
      case "info" => info(msg)
      case "error" => error(msg)
      case _ => "Not supported type"
    } //end of match
    add(feedbackPanel)
  } //end of showMsg  

  /**
   * To do the initial operations of a page
   */
  override def onInitialize() {
    log.info("Entering onInitialize()")
    super.onInitialize()
    this.menulv.setVisible(false)
    log.info("Leaving onInitialize()")
  }
 def isAdminOrSCRole(userRoles: List[UserEntity]) = {
    userRoles.filter(ur => ur.funcID == UserRole.ADMIN || ur.funcID == UserRole.SC).size > 0
  }
}