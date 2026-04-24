package net.metrosystems.ufm.stockordercorr.comp

import java.util.Date
import scala.collection.JavaConversions.asScalaBuffer
import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.panel.MSYellowPanel
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.stockordercorr.StockOrderCorrScreen
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings

class StockOrderCorrYellowPanel(id: String, var pageParam: PageParameters, mainPage : StockOrderCorrScreen) extends MSYellowPanel(id) {
	 
	
   /* Create a modal window component and add it to the Panel */
  
   log.info("Yellow Panel Page param " +pageParam.toString())

   /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
  // val modalpanel = new StockOrderCorrFilterPanel(modal.getContentId, modal, pageParam,mainPage)  
  var isModalEnabled = true
  val modalpanel = new StockOrderCorrFilterPanel(modal.getContentId, modal, pageParam,mainPage) {
      override protected def onConfigure() = {
        setEnabled(isModalEnabled)
      } 
  }

   val dateFormat = getSession().asInstanceOf[RootSession].dateFormat
  
  
  
	val yellowPnlForm = new Form("YellowPanelForm")
	this add (yellowPnlForm)
	this.setOutputMarkupId(true)
	yellowPnlForm.setOutputMarkupId(true)
	
	val wmc = new WebMarkupContainer("yellowwmc")  
	wmc.setOutputMarkupId(true)
	wmc.setOutputMarkupPlaceholderTag(true)
  
  

  val modallink = MSAjaxLink("showModalPuar", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.purArea, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink")
    })
  modallink.setOutputMarkupId(true)

  val modallink2 = MSAjaxLink("showModalAssortment", 
    (target: AjaxRequestTarget) => {
     openModal(modalpanel.assortment, target)
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call modallink2")
    })

  val modallink4 = MSAjaxLink("showModalOrderDay", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.delDayFrom, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink4")
    })
  
  val modallink5 = MSAjaxLink("showModalDeliveryDay", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel.delDayFrom, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink5")
    })
  
	/* To display the additional filter image */
	var adlFilterImg = MSAjaxLink("additionalFilter", 
    (target: AjaxRequestTarget) => {
    	openModal(modalpanel.artNo, target)
    })(MSCompSettings(() => mainPage.filterImg))
	
	adlFilterImg.setOutputMarkupId(true)
	adlFilterImg.setOutputMarkupPlaceholderTag(true)
  
	
	/* To show and hide the additional filter image in yellow panel */
	def showAdditionalFilterImg(show:Boolean, target: AjaxRequestTarget) {
		//mainPage.filterImg = show
  	target.add(wmc)
	} 	
	
	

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


  
  var vPuar = pageParam.getValues("paramPUAR").head.toString
  var vAssortment = ""
  if (pageParam.getValues("paramAssortment").head != null && !(pageParam.getValues("paramAssortment").head.equals(""))) {
	vAssortment = pageParam.getValues("paramAssortment").head.toString
  }
  
//20120907:BSR:on opening the filter from the menu, order day and delivery day from and delivery day until should be empty
/*
  var vOrderDay = pageParam.getValues("paramOrdDay").head.toString
  var vDeliveryDayFrom = pageParam.getValues("paramDelDayFrom").head.toString
  var vDeliveryDayUntil = pageParam.getValues("paramDelDayUntil").head.toString
*/
  val session = getSession().asInstanceOf[RootSession]
  
  
  val isFromFilter = pageParam.get("isFromfilter").toString
  var vOrderDay         = ""
  var vDeliveryDayFrom  = ""
  var vDeliveryDayUntil = ""      
  if (isFromFilter != null && isFromFilter.equals("true")  ) {
	   vOrderDay =  pageParam.getValues("paramOrdDay").head.toString
	   vDeliveryDayFrom =  pageParam.getValues("paramDelDayFrom").head.toString
	   vDeliveryDayUntil = pageParam.getValues("paramDelDayUntil").head.toString
  }else {
	   vOrderDay         = session.dateFormat format new Date(System.currentTimeMillis())
	   vDeliveryDayFrom  =  session.dateFormat format (DateUtil.getNextDayDate())
	   vDeliveryDayUntil = session.dateFormat format (DateUtil.getNextDayDate())
  }
  
  var vDeliveryDay = {
    if (vDeliveryDayFrom!=null && !vDeliveryDayFrom.isEmpty()) {
    	if (vDeliveryDayUntil!=null && !vDeliveryDayUntil.isEmpty())
         vDeliveryDayFrom+"-"+ vDeliveryDayUntil
         else   vDeliveryDayFrom
    }else     
    vDeliveryDayUntil
  }
     
  
  
  modallink.add(new MSLabel("vPuar", VarModel(vPuar)))
  modallink2.add(new MSLabel("vAssortment", VarModel(vAssortment)))
  modallink4.add(new MSLabel("vOrderDay", VarModel(vOrderDay)))
  modallink5.add(new MSLabel("vDeliveryDay", VarModel(vDeliveryDay)))
  

  
  /**
   * Add all the AjaxLink's components to the Panel
   */
  wmc.add(modallink)
  wmc.add(modallink2)
  wmc.add(modallink4)
  wmc.add(modallink5)
  wmc.add(adlFilterImg)
  
  // @todo later
  //wmc.add(modeImg)
  
   	
  yellowPnlForm.add(wmc)
  
  
  /* This method is over ridden to set the  width and height of the modal window.
   * Callback method that will be called from javascript on F7 - see F7Behavior for binding
   * overwrite this method to change the action that will take place in response to f7 keystroke
   */
  override def onInitialize() {
    super.onInitialize()
  /* To set the initial width and height of a filter dialog */
    modal.setInitialWidth(490)
	modal.setInitialHeight(630)    
    modal.setContent(modalpanel)
//    add(new F7Behavior(f7CallbackFN))  
//    add(new F8Behavior(modalpanel.onExecute))
    add(modal)
  }
}
