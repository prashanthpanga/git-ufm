package net.metrosystems.ufm.storetourmaintenance

import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.ufm.storetourmaintenance.com.STMYellowPanel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.request.resource.ContextRelativeResource
import org.apache.wicket.markup.html.WebMarkupContainer
import net.metrosystems.ufm.storetourmaintenance.entity.STMFilterEntity
import net.metrosystems.ufm.storetourmaintenance.entity.STMPanelEntity
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity
import net.metrosystems.ufm.storetourmaintenance.entity.STMGlue
import net.metrosystems.ufm.storetourmaintenance.com.STMPanel
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.masterdata.StoreInfoGlue
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.storetourmaintenance.entity.STMOperations
import java.util.Date
import net.metrosystems.base.util.DateUtil
import java.text.SimpleDateFormat

class STMScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  def pageCaption(): String = { "Store Tour Maintenance" }
  def content(): String = { "Store Tour Maintenance" }

  /**To capture session and get list of assortments**/
  val session = getSession().asInstanceOf[RootSession]

  val assrtdbList: List[AssortmentEntity] = session.userAssortments

  /** To decide whether the search results need to be shown or not */
  var isStoreListVisible = false

  val operation = new STMOperations(this)

  /** Yellow Panel --Button Panel and Empty image */
  var yelPanel: STMYellowPanel = null
  def yellowPanel = getYellowPanel
  def getYellowPanel(): STMYellowPanel = {
    if (yelPanel == null) { yelPanel = new STMYellowPanel("yellowPanel", pageParams, this) }
    yelPanel
  } //end getYellowpanel

  /**Button  Panel creation**/
  var btnPanel: STMButtonPanel = null
  def buttonPanel = getButtonPanel
  def getButtonPanel: STMButtonPanel = {
    if (btnPanel == null) { btnPanel = new STMButtonPanel("buttonPanel", this) }
    btnPanel
  } //end getButtonPanel

  /**
   * The lazy val is initialized on demand when first time they are used.
   * The pageParams variable calls determinePageParam method to set all the
   * parameters that are needed for Stock Assignment. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method
   */

  lazy val pageParams = loadPageParams

  def loadPageParams = {

    var isFromFilter = if (!pageParameters.get("isFromFilter").isNull() && !pageParameters.get("isFromFilter").equals("")) pageParameters.get("isFromFilter").toString
    if (isFromFilter != null && isFromFilter.equals("true")) {
      val puar = pageParameters.get("paramPUAR").toString()
      /*val paramOrdDay = {
        if (pageParameters.get("paramOrdDay").toString == null || pageParameters.get("paramOrdDay").toString == "") null
        else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramOrdDay").toString)
      } */
      pageParameters
    } else {
      if (!pageParameters.get("paramPUAR").isNull) {
        rootPageParameters.set("paramPUAR", pageParameters.get("paramPUAR").toString)
        //  rootPageParameters.set("paramOrdDay", session.dateFormat format new Date(System.currentTimeMillis()))
      } else {
        val selPuar = rootSession.capture.get(rootSession.sel_puar) match {
          case Some(puar) => checkEksg(puar.asInstanceOf[Int])
          case None       => rootSession.getEksg()
        }
        val saPuarSet = assrtdbList.map(_.puar).distinct.sorted
        rootPageParameters.set("paramPUAR", saPuarSet.contains(selPuar) match {
          case true => selPuar
          case _    => if (saPuarSet.size >= 1) saPuarSet.head else 0
        })
        //  rootPageParameters.set("paramOrdDay", session.dateFormat format new Date(System.currentTimeMillis()))
      }
    }
  }

  def getSelFilterEntity(): STMFilterEntity = { 
    val isFromFilter = pageParameters.get("isFromFilter").toString
    var filterEntity: STMFilterEntity = null
    if ((isFromFilter != null && isFromFilter.equals("true"))) {
      val paramPUAR = pageParameters.get("paramPUAR").toString()
      /*  var paramOrdDay = {
        if (pageParameters.get("paramOrdDay").toString == null || pageParameters.get("paramOrdDay").toString == "") null
        else getSession().asInstanceOf[RootSession].dateFormat.parse(pageParameters.get("paramOrdDay").toString)
      } */
      /** create filter panel with selected data */
      filterEntity = STMFilterEntity(paramPUAR.toInt)
    }
    filterEntity
  }

  var selFLEnty = getSelFilterEntity()

  val storeGlue = new STMGlue(getLoggedInUserID())

  /**collect the database entities*/
  var storesList = getStoreList()
  def getStoreList(): ListBuffer[STMPanelEntity] = {
    if (selFLEnty != null) storeGlue.getStoresList(selFLEnty)
    else ListBuffer.empty
  }

  /** To Display Pie image when the screen is launched first time ....  **/
  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(!this.isStoreListVisible)
  img.setOutputMarkupId(true)
  img.setOutputMarkupPlaceholderTag(true)
  this.add(img)

  /**
   * creating the DIV Blocks, so one can address the Storegroup Block
   */
  val showDataWmc = new WebMarkupContainer("DataWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isStoreListVisible)
    }
  }
  showDataWmc.setOutputMarkupId(true)
  showDataWmc.setOutputMarkupPlaceholderTag(true)
  this add showDataWmc

  /**
   * To get the filter entity
   */
  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(storesList: ListBuffer[STMPanelEntity]): Unit = {
    if (storesList.isEmpty) {
      isStoreListVisible = false
      img.setVisible(true)
      showDataWmc.setVisible(false)
    } else {
      isStoreListVisible = true
      img.setVisible(false)
      showDataWmc.setVisible(true)
    }
  } //end of setVisibilityStatus

  //change the visibility 
  setVisibilityStatus(storesList)
  var storePanel: STMPanel = getStorePanel

  def getStorePanel: STMPanel = {
    storePanel = new STMPanel("storeTourPanel", storesList.toList, selFLEnty, this)
    showDataWmc.add(storePanel)
    storePanel
  }

}
  