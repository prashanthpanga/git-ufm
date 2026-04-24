package net.metrosystems.ufm.supplierassignment.comp

import scala.collection.JavaConversions.asScalaBuffer
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import java.util.Date
import org.apache.wicket.behavior.AttributeAppender
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.ufm.common.util.UFMUtils.{ getGreenBoldAttModifier, getRedBoldAttModifier }
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.component.label.MSLabel
import org.apache.wicket.model.IModel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.util.MSCompSettings

class SAYellowPanel(id: String, var pageParam: PageParameters, ms: SAScreen) extends MSYellowPanel(id) {

  var isModalEnabled = true

  val modalpanel = new SAFilterPanel(modal.getContentId, modal, pageParam, ms) {
    override protected def onConfigure() = {
      setEnabled(isModalEnabled)
    }    
  }

  val yellowPnlForm = new Form("YellowPanelForm")
  this add (yellowPnlForm)
  this.setOutputMarkupId(true)
  yellowPnlForm.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("yellowwmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)

  /**
   * Create an AjaxLink component for each of the Label components used
   */
  
   val mLinkPuar = MSAjaxLink("showModalpuar",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.puarcmp, target)
    })
  
  val mLink1Assrt = MSAjaxLink("showModalassrt",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.assrtcmp, target)
    })
  
  /*val mLinkStatus = new MSAjaxLink("showModalstatus") {
    def onClick(target: AjaxRequestTarget) {
      openModal(modalpanel.assrtcmp, target)
    }
    def onError(target: AjaxRequestTarget) {}
  }

  val mLinkPeriodFrom = new MSAjaxLink("showModalperiodfrom") {
    def onClick(target: AjaxRequestTarget) {
      openModal(modalpanel.assrtcmp, target)
    }
    def onError(target: AjaxRequestTarget) {}
  }

  var mLinkPeriodTo = new MSAjaxLink("showModalperiodto") {
    def onClick(target: AjaxRequestTarget) {
      openModal(modalpanel.assrtcmp, target)
    }
    def onError(target: AjaxRequestTarget) {}
  }*/

  var mLinkOrdDay = MSAjaxLink("showModalOrderDay",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.orderDay, target)
    })
  var mLinkDDSID = MSAjaxLink("showModalDDSID",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.deliveryDaySID, target)
    })
  /*var mLinkDDDC = MSAjaxLink("showModalDDDC",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.deliveryDayDC, target)
    })*/
  var mLinkCTime = MSAjaxLink("showModalCTime",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.cutOffTime, target)
    })
  var mLinkAQty = MSAjaxLink("showModalArtWQty",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.artWithQuant, target)
    })
  var mLinkSQty = MSAjaxLink("showModalStrWQty",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.storesWithQuant, target)
    })
  var mLinkQGyp = MSAjaxLink("showModalQtyGap",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.quantityGap, target)
    })
  var mLinkStGroup = MSAjaxLink("showStoreGoup",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.storeGroups, target)
    })

  /* To display the additional filter image */
  var adlFilterImg = MSAjaxLink("additionalFilter",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.assrtcmp, target)
    })(MSCompSettings(() => ms.filterImg))
  adlFilterImg.setOutputMarkupId(true)
  adlFilterImg.setOutputMarkupPlaceholderTag(true)

  /**
   * *************
   * How to Set focus to a Modal window:
   * target.focusComponent(component)
   * This will do the trick, when component is equal to the name of your panel
   * that is the content of the modal window and then the component name itself.
   *
   * appenJavaScript in this Case will NOT work.
   * Reason for this:
   * at the end of an Ajax operation Wicket trys to set the focus back to
   * the component that initialised the Ajax behavior. Therefor it will override
   * your focus settings.
   * with target.focusComponent on the other Hand you change this regular wicket
   * behavior to not focus the calling component but the component you want.
   * ************
   */
  def openModal(component: Component, target: AjaxRequestTarget) {
    target.focusComponent(component)

    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(580)
    modal.setInitialHeight(620)

    /*
     * The Reason for:
     * 		target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  } //end of openModal

  /**
   *  TD Labels - Read the values from the page parameters
   */
  var vassortment = pageParam.get("asrt")
  var vpuar = pageParam.get("puar")
  var vorderDay = pageParam.get("od")
  /*var vperiodFrom = pageParam.get("periodFrom")
  var vperiodTo = pageParam.get("periodTo")*/
  var vdeliveryDaySID = pageParam.get("ddsid")
  var vdeliveryDayDC = pageParam.get("dddc")
  var vcutOffTime = pageParam.get("cut")
  var vartWithQuant = pageParam.get("awq").toBoolean
  var vstoresWithQuant = pageParam.get("swq").toBoolean
  var vquantityGap = pageParam.get("qg")
  //var vstatus = pageParam.get("status")
  var vSgNo = pageParam.get("sgno").toString()
  var vArtNo = pageParam.get("artno").toString()
  var vSubSysNo = pageParam.get("subsysno").toString()
  var vArtDesc = pageParam.get("artdesc").toString()
  var vsupp = pageParam.get("supp").toString()
  var stGrpName = pageParam.get("stgrpname").toString()
  
    ms.filterImg = if ((vSgNo != null && vSgNo.trim().size > 0) || (vArtNo != null && vArtNo.trim().size > 0)
        || (vSubSysNo != null && vSubSysNo.trim().size > 0) ||(vArtDesc != null && vArtDesc.trim().size > 0) 
        || (vsupp != null && vsupp.trim().size > 0) ) true else false 

  /**
   * Create label components, associate models and add the components to the
   * concerned AjaxLink component
   */
  mLink1Assrt.add(MSLabel("vassortment", VarModel(vassortment)))
  mLinkPuar.add(MSLabel("vpuar", VarModel(vpuar)))
  mLinkOrdDay.add(MSLabel("vorderDay", VarModel(vorderDay)))
  mLinkDDSID.add(MSLabel("vdeliveryDaySID", VarModel(vdeliveryDaySID)))
 // mLinkDDDC.add(MSLabel("vdeliveryDayDC", VarModel(vdeliveryDayDC)))
  mLinkCTime.add(MSLabel("vcutOffTime", VarModel(vcutOffTime)))
  mLinkAQty.add(MSCheckBox("vartWithQuant", VarModel(vartWithQuant)))
  mLinkSQty.add(MSCheckBox("vstoresWithQuant", VarModel(vstoresWithQuant)))
  mLinkQGyp.add(MSLabel("vquantityGap", VarModel(vquantityGap)))
  mLinkStGroup.add(MSLabel("vstoreGroup", VarModel(stGrpName)))
  
  /*mLinkStatus.add(MSLabel("vstatus", VarModel(vstatus)))
  mLinkPeriodFrom.add(MSLabel("vperiodFrom", VarModel(vperiodFrom)))
  mLinkPeriodTo.add(MSLabel("vperiodTo", VarModel(vperiodTo)))*/


  /**
   * To get the getMSLabel
   */
  def getMSLabel[T](wid: String, model: IModel[T], isForExported: Boolean = false): MSLabel[T] = {
    var msLbl = new MSLabel[T](wid, model) {
      override def onConfigure() = {
        super.onConfigure()
        isForExported match {
          case true => this.add(getRedBoldAttModifier())
          case false => this.add(getGreenBoldAttModifier())
        }
      }
    }
    msLbl
  } //getMSLabel 

  /**
   *  Create a modal window component and add it to the Panel
   */

  /* modal.setTitle(new ResourceModel("lModalTitle"))
  modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {}
  })*/


  /**
   * Add all the AjaxLink's components to the Panel
   */
  wmc.add(mLinkPuar)
  wmc.add(mLink1Assrt)
  /*wmc.add(mLinkStatus)
  wmc.add(mLinkPeriodFrom)
  wmc.add(mLinkPeriodTo)*/
  wmc.add(mLinkOrdDay)
  wmc.add(mLinkDDSID)
 // wmc.add(mLinkDDDC)
  wmc.add(mLinkCTime)
  wmc.add(mLinkAQty)
  wmc.add(mLinkSQty)
  wmc.add(mLinkQGyp)
  wmc.add(mLinkStGroup)
  wmc.add(adlFilterImg)
  wmc.add(modal)
  yellowPnlForm.add(wmc)

  
 
  /* To show and hide the additional filter image in yellow panel */
  def showAdditionalFilterImg(show: Boolean, target: AjaxRequestTarget) {
    ms.filterImg = show
    target.add(wmc)
  }

  /* This method is over ridden to set the  width and height of the modal window.
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */
  override def onInitialize() {
    super.onInitialize()
    /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(580)
    modal.setInitialHeight(620)
    modal.setContent(modalpanel)
    add(modal)
  }
  /**
   * Start Form processing via Ajax ... .
   * be sure that all FormComponents are already added to the form!!!
   */
  AjaxFormValidatingBehavior.addToAllFormComponents(yellowPnlForm, "onblur");
} // end of SAYellowPanel  class 

