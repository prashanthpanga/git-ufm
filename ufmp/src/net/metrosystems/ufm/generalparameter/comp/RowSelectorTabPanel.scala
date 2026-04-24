package net.metrosystems.ufm.generalparameter.comp
import scala.annotation.serializable
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.behavior.BlockingAjaxCallListener
import net.metrosystems.ufm.generalparameter.entity.RowselectorEntity
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootAppConstants
import scala.collection.JavaConversions._
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.repeater.RepeatingView
import org.apache.wicket.Component
import net.metrosystems.base.web.RootApp

/**
 * SteeringParamTabPanel Companion object
 */
object RowSelectorTabPanel {
  def apply(id: String, isAdmin: Boolean, parent: GeneralParameter) = {
    new RowSelectorTabPanel(id, isAdmin, parent)
  }
}
class RowSelectorTabPanel(id: String, isAdmin: Boolean, parent: GeneralParameter) extends Panel(id) with ButtonAction {

  var stpEntity = getEntityData
  val STORE_QTY_SCREEN = "StoreQtyArtDetailsPanel"

  val RowSelectorForm = new Form("RowSelectorForm")
  this add (RowSelectorForm)
  RowSelectorForm.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("mainwmc")
  mainwmc.setOutputMarkupId(true)
  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)

  val wmcparent = new WebMarkupContainer("minmaxid")
  wmcparent.setOutputMarkupId(true)
  wmcparent.add(wmc)
  var dcVisibilityMap = Map.empty[Int, List[Component]]

  mainwmc add wmcparent
  RowSelectorForm.add(mainwmc)

  val collapseLnk = new AjaxLink("collapseLnk") {
    def onClick(target: AjaxRequestTarget) {
      // here we go through the list of objects where the visibility has to toggle
      var value = dcVisibilityMap(1)
      value.foreach(a => a.setVisible(!a.isVisible()))
      target.add(this.getParent())
    }
    override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
      super.updateAjaxAttributes(attributes)
      attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
    }
  } // end of collapseLnk
  collapseLnk.setOutputMarkupId(true)
  collapseLnk.setOutputMarkupPlaceholderTag(true)
  collapseLnk.setVisible(wmc.isVisible())
  wmcparent.add(collapseLnk)

  val expandLnk = new AjaxLink("expandLnk") {
    def onClick(target: AjaxRequestTarget) {
      // here we go through the list of objects where the visibility has to toggle
      var value = dcVisibilityMap(1)
      value.foreach(a => a.setVisible(!a.isVisible()))
      target.add(this.getParent())
    }
    override def updateAjaxAttributes(attributes: AjaxRequestAttributes) = {
      super.updateAjaxAttributes(attributes)
      attributes.getAjaxCallListeners().add(BlockingAjaxCallListener())
    }
  } //end of collapseLnk
  expandLnk.setOutputMarkupId(true)
  expandLnk.setOutputMarkupPlaceholderTag(true)
  expandLnk.setVisible(!wmc.isVisible())
  wmcparent.add(expandLnk)

  wmc.setOutputMarkupId(true)
  wmc.setVisible(!expandLnk.isVisible())
  wmc.setOutputMarkupPlaceholderTag(true)

  var itemList = List(collapseLnk, expandLnk, wmc)
  dcVisibilityMap += (1 -> itemList)

  val commercialSuppliercb = MSAjaxCheckBox("commercialSupplier", VarModel(stpEntity.commercialsupplier, stpEntity.commercialsupplier_=),
    commercialSuppliercbButtonPanel, wmc)

  val OrderDayCb = MSAjaxCheckBox("orderdays", VarModel(stpEntity.orderdays, stpEntity.orderdays_=),
    OrderDayCbButtonPanel, wmc)
  val LeadTimeCb = MSAjaxCheckBox("leadTime", VarModel(stpEntity.leadtime, stpEntity.leadtime_=),
    LeadTimeCbButtonPanel, wmc)
  val DelieveryDaysCb = MSAjaxCheckBox("DelieveryDays", VarModel(stpEntity.delivertytime, stpEntity.delivertytime_=),
    DelieveryDaysCbButtonPanel, wmc)
  val NextOrderDaycb = MSAjaxCheckBox("NextOrderDay", VarModel(stpEntity.nextOrderDay, stpEntity.nextOrderDay_=),
    NextOrderDaycbButtonPanel, wmc)
  val NextDelieveryDayCb = MSAjaxCheckBox("NextDelieveryDay", VarModel(stpEntity.nextDelieveryday, stpEntity.nextDelieveryday_=),
    NextDelieveryDayCbButtonPanel, wmc)
  val overnxtorddayCb = MSAjaxCheckBox("overnxtordday", VarModel(stpEntity.overnxtordday, stpEntity.overnxtordday_=),
    overnxtorddayButtonPanel, wmc)
  val overnxtdeldateCb = MSAjaxCheckBox("overnxtdeldate", VarModel(stpEntity.overnxtdeldate, stpEntity.overnxtdeldate_=),
    overnxtdeldateButtonPanel, wmc)

  val monselloutcb = MSAjaxCheckBox("monsellout", VarModel(stpEntity.monSellOut, stpEntity.monSellOut_=),
    monselloutButtonPanel, wmc)

  val selloutcb = MSAjaxCheckBox("sellout", VarModel(stpEntity.sellOut, stpEntity.sellOut_=),
    selloutButtonPanel, wmc)

    /**  In order to get the entity data when ever user selects the particular row 
      .Based on components wicket id these entities are fetched */
    
  def getEntityData: net.metrosystems.ufm.generalparameter.entity.RowselectorEntity = {
    val rowSelEntity = RowselectorEntity()
    val map = mapAsScalaMap(RootApp.adminPrefRowSelMap)
    mapAsScalaMap(RootApp.adminPrefRowSelMap).foreach { ele =>
      {
        ele._1 match {
          case "StoreQtyArtDetailsPanel" => {
            ele._2.foreach(rowMap => {
              rowMap._1 match {
                case "commsuppWmc"       => rowSelEntity.commercialsupplier = rowMap._2
                case "orddaysWmc"        => rowSelEntity.orderdays = rowMap._2
                case "ldtimeWmc"         => rowSelEntity.leadtime = rowMap._2
                case "deldaysWmc"        => rowSelEntity.delivertytime = rowMap._2
                case "nxtorddayWmc"      => rowSelEntity.nextOrderDay = rowMap._2
                case "nxtdeldateWmc"     => rowSelEntity.nextDelieveryday = rowMap._2
                case "overnxtorddayWmc"  => rowSelEntity.overnxtordday = rowMap._2
                case "overnxtdeldateWmc" => rowSelEntity.overnxtdeldate = rowMap._2
                case "monsellout"        => rowSelEntity.monSellOut = rowMap._2
                case "sellout"           => rowSelEntity.sellOut = rowMap._2

                case _                   =>
              }
            })
          }
          case _ => {}
        }
      }
    }

    rowSelEntity

  }

  /* whenever user selects particular columns it is captured in zb_user_prefernces table .
      Based on these values components in store quantity screen are enabled or disabled  */

  def commercialSuppliercbButtonPanel = (target: AjaxRequestTarget) => {
    RootApp.captureAndSetAdminPreferenceinMap("commsuppWmc", stpEntity.commercialsupplier, STORE_QTY_SCREEN)
    parent.btnPanel.setBtnEnabled(true, target)
  }

  def OrderDayCbButtonPanel = (target: AjaxRequestTarget) => {
    RootApp.captureAndSetAdminPreferenceinMap("orddaysWmc", stpEntity.orderdays, STORE_QTY_SCREEN)
    parent.btnPanel.setBtnEnabled(true, target)
  }

  def LeadTimeCbButtonPanel = (target: AjaxRequestTarget) => {
    RootApp.captureAndSetAdminPreferenceinMap("ldtimeWmc", stpEntity.leadtime, STORE_QTY_SCREEN)
    parent.btnPanel.setBtnEnabled(true, target)
  }

  def DelieveryDaysCbButtonPanel = (target: AjaxRequestTarget) => {
    RootApp.captureAndSetAdminPreferenceinMap("deldaysWmc", stpEntity.delivertytime, STORE_QTY_SCREEN)
    parent.btnPanel.setBtnEnabled(true, target)
  }

  def NextOrderDaycbButtonPanel = (target: AjaxRequestTarget) => {
    RootApp.captureAndSetAdminPreferenceinMap("nxtorddayWmc", stpEntity.nextOrderDay, STORE_QTY_SCREEN)
    parent.btnPanel.setBtnEnabled(true, target)
  }

  def NextDelieveryDayCbButtonPanel = (target: AjaxRequestTarget) => {
    RootApp.captureAndSetAdminPreferenceinMap("nxtdeldateWmc", stpEntity.nextDelieveryday, STORE_QTY_SCREEN)
    parent.btnPanel.setBtnEnabled(true, target)
  }

  def overnxtorddayButtonPanel = (target: AjaxRequestTarget) => {
    RootApp.captureAndSetAdminPreferenceinMap("overnxtorddayWmc", stpEntity.overnxtordday, STORE_QTY_SCREEN)
    parent.btnPanel.setBtnEnabled(true, target)
  }

  def overnxtdeldateButtonPanel = (target: AjaxRequestTarget) => {
    RootApp.captureAndSetAdminPreferenceinMap("overnxtdeldateWmc", stpEntity.overnxtdeldate, STORE_QTY_SCREEN)
    parent.btnPanel.setBtnEnabled(true, target)
  }

  def monselloutButtonPanel = (target: AjaxRequestTarget) => {
    RootApp.captureAndSetAdminPreferenceinMap("monsellout", stpEntity.monSellOut, STORE_QTY_SCREEN)
    parent.btnPanel.setBtnEnabled(true, target)
  }

  def selloutButtonPanel = (target: AjaxRequestTarget) => {
    RootApp.captureAndSetAdminPreferenceinMap("sellout", stpEntity.sellOut, STORE_QTY_SCREEN)
    parent.btnPanel.setBtnEnabled(true, target)
  }

  /** Method to respond for button panel save.*/

  override def onSaveClick(target: AjaxRequestTarget) {
    RootApp.setAdminPreferencesInDB(RootAppConstants.UFMADMIN)
    parent.btnPanel.setBtnEnabled(false, target)

  } // end of save

  /**
   * Method to respond for button panel cancel.
   */

  override def onCancelClick(target: AjaxRequestTarget) {

    parent.btnPanel.setBtnEnabled(false, target)

  } // end of cancel click.  

  AjaxFormValidatingBehavior.addToAllFormComponents(RowSelectorForm, "onchange");

}
