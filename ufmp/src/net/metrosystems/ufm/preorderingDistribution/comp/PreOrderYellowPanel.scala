package net.metrosystems.ufm.preorderingDistribution.comp

import java.util.Date
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.preorderingDistribution.PreOrderingDistScreen
import net.metrosystems.base.web.RootApp

class PreOrderYellowPanel(id: String, var pageParam: PageParameters, ms: PreOrderingDistScreen) extends MSYellowPanel(id)  {
 /** Create a modal window component and add it to the Panel */
 
  
  var isModalEnabled = true
  val modalpanel = new PreOrderFilterPanel(modal.getContentId, modal, pageParam, ms) {
      override protected def onConfigure() = {
        setEnabled(isModalEnabled)
      } 
  }   

  /** Create form and wmc */
  val yellowPnlForm = new Form("YellowForm")
  this add (yellowPnlForm)
  this.setOutputMarkupId(true)
  yellowPnlForm.setOutputMarkupId(true)

  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)

  /** create links, labels and add them to yellow panel at the end*/

  val puarLink = MSAjaxLink("showModalPuar",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.puar, target)
    }, 
    (target: AjaxRequestTarget) => {
      log.error("error on call PUAR")
    })

  puarLink.setOutputMarkupId(true)

  /** create links, labels and add them to yellow panel at the end*/

  val assortmentLink = MSAjaxLink("showModalAssortment",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.assortment, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  
  assortmentLink.setOutputMarkupId(true)

    
  val salesPeriodLink = MSAjaxLink("showModalSalesPeriod",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.salesPeriodCmp, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  salesPeriodLink.setOutputMarkupId(true)
  
  val capturePeriodLink = MSAjaxLink("showModalCapturePeriod",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.capturePeriodCmp, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  capturePeriodLink.setOutputMarkupId(true)
  
  
 val salesDescLink = MSAjaxLink("showModalSalesDesc",
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.descriptionCmp, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  salesDescLink.setOutputMarkupId(true)
  /*status,showModalStatus, lstatus*/
    
 val statusLink = MSAjaxLink("showModalStatus",
    (target: AjaxRequestTarget) => {
     openModal(modalpanel.puar, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  statusLink.setOutputMarkupId(true)
   val IdLink = MSAjaxLink("showModalId",
    (target: AjaxRequestTarget) => {
     openModal(modalpanel.puar, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  IdLink.setOutputMarkupId(true)
   /*val CotLink = MSAjaxLink("showModalCot",
    (target: AjaxRequestTarget) => {
     openModal(modalpanel.puar, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call ValidFrom")
    })
  CotLink.setOutputMarkupId(true)*/
 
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

    /**
     * The Reason for:
     *    target.append.....
     * is to avoid the Warning "Do you want to navigate away from this page"
     * Which opens up upon reloading the current page with a modal dialog open
     * Source: http://apache-wicket.1842946.n4.nabble.com/How-to-redirect-from-a-ModalWindow-td1889646.html
     */

    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  } //end openModal

  /** Get the page parameters */
  var prmPuar = pageParam.get("paramPUAR").toString()
  var prmAssortment = pageParam.get("paramAssortment").toString()
  var paramSalesPeriod = pageParam.get("paramSalesPeriod").toString()
  var paramCapturePeriod = pageParam.get("paramCapturePeriod").toString()
  
  var paramSalesDesc = pageParam.get("paramSalesDesc").toString()
  var paramStatus = pageParam.get("paramStatus").toString()
  
  var paramDefId = pageParam.get("paramDefId").toString()
  
  
 
  /**Prepare labels and their models*/
  puarLink.add(new MSLabel("puar", VarModel(prmPuar)))
  assortmentLink.add(new MSLabel("assortment", VarModel(prmAssortment)))
  salesPeriodLink.add(new MSLabel("salesPeriod", VarModel(paramSalesPeriod)))
  capturePeriodLink.add(new MSLabel("capturePeriod", VarModel(paramCapturePeriod)))
  salesDescLink.add(new MSLabel("salesDesc", VarModel(paramSalesDesc)))
  statusLink.add(new MSLabel("status", VarModel(paramStatus)))
   IdLink.add(new MSLabel("pID", VarModel(paramDefId)))
  
  /* val dtFormat = DateUtil.dateFormat
  var currentState=""
  val currentDate = new Date()
 
   (!paramCapturePeriod.isEmpty() && !ms.cot.isEmpty()) match{
    case true => {
      (currentDate.after(DateUtil.toSqlDate(paramCapturePeriod.split("-").last.trim()))) match
      {
        case true=>DateUtil.isSameDay(currentDate, DateUtil.toSqlDate(paramCapturePeriod.split("-").last.trim())) match{
          case true=>if(ms.StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)).substring(0, 5)) > ms.StringHHmmToIntHHmm(ms.cot + ":00")) {currentState="Open"} else {currentState="Yet to Open"}
            case false=>currentState=""
        }
      case false =>currentState="Yet to Open"
      }
    }
    case false => currentState=""
  }
  
   (!paramSalesPeriod.isEmpty() && !currentState.equalsIgnoreCase("Yet to Open") && !ms.cot.isEmpty()) match{
    case true => {
      (currentDate.after(DateUtil.toSqlDate(paramSalesPeriod.split("-").last.trim()))) match
      {
        case true=>DateUtil.isSameDay(currentDate, DateUtil.toSqlDate(paramSalesPeriod.split("-").last.trim())) match{
          case true => currentState="Open"
          case false=> currentState="Closed"
        }
      case false =>currentState="Open"
      }
    }
    case false => 
  }
  statusLink.add(new MSLabel("status", VarModel(currentState)))*/
  // IdLink.add(new MSLabel("pID", VarModel(ms.defId)))
   //   CotLink.add(new MSLabel("pCot", VarModel(ms.cot)))
   /** Add all the AjaxLink's components to the Panel */
  wmc.add(puarLink)
  wmc.add(assortmentLink)
  wmc.add(salesPeriodLink)
  wmc.add(capturePeriodLink)
  wmc.add(salesDescLink)
  wmc.add(statusLink)
  wmc.add(IdLink)
 //  wmc.add(CotLink)
  yellowPnlForm.add(wmc)

  /** This method is over ridden to set the  width and height of the modal window.*/
  override def onInitialize() {
    super.onInitialize()
    /** To set the initial width and height of a filter dialog */
    modal.setInitialWidth(485)
    modal.setInitialHeight(430)
    modal.setContent(modalpanel)
    add(modal)
  } //end of onInitialize
}
