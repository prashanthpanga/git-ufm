package net.metrosystems.ufm.stockordercorr

import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.component.util.MSAjaxSettings.convert
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.ufm.common.user.UserRole



class StockOrderCorrButtonPanel(id: String, mainPage: StockOrderCorrScreen) extends StockOrderCorrButtonAction(id) {

  /* Button form */
  val btnPanelForm = new Form("StockOrderCorrButtonForm")
  this.add(btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  /* To set the visibility of the button panel and  
	 * if required individual buttons  
	 */
  var isDataExists = (mainPage.masterLbOrds != null && mainPage.masterLbOrds.size > 0)
  var isArtBlockVisible = true

  var enableSaveBtn = false
  var enableOrderBtn = true
  var enableRefreshBtn = true
  var isOrdersExists = false

  /* Container to hold the button components for stock order */
  val stkOrdWMC = new WebMarkupContainer("stkordcorrwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDataExists)
    }
  } //end of stkOrdWMC  

  stkOrdWMC.setOutputMarkupId(true)
  stkOrdWMC.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(stkOrdWMC)

  //#W6S  
  /* Adding buttons to the button Panel */
  /*   var stkOrdCorrSaveDisable = new MSAjaxLink("StkOrdCorrSaveDisable") {
    def onClick(target: AjaxRequestTarget) {
    }
    def onError(target: AjaxRequestTarget) {}
    override protected def onConfigure() = {
      setVisibilityAllowed(!enableSaveBtn)
      setEnabled(false)
    }
  } //end of btnOkArtPnl
  stkOrdCorrSaveDisable.setOutputMarkupId(true)
	stkOrdWMC.add(stkOrdCorrSaveDisable)*/

  val stkOrdCorrSaveDisableOnClick = (target: AjaxRequestTarget) => {}
  val stkOrdCorrSaveDisableSettings = MSCompSettings(() => { !enableSaveBtn }, () => { false })
  var stkOrdCorrSaveDisable = MSAjaxLink("StkOrdCorrSaveDisable", stkOrdCorrSaveDisableOnClick, (target: AjaxRequestTarget) => {}, stkOrdWMC, toolTip = "Save")(stkOrdCorrSaveDisableSettings)
  stkOrdCorrSaveDisable.setOutputMarkupId(true)
  stkOrdWMC.add(stkOrdCorrSaveDisable)
  //#W6E

  //#W6S	
  /* Adding buttons to the button Panel */
  /*	var stkOrdCorrSave = new MSAjaxLink("StkOrdCorrSave") {
    def onClick(target: AjaxRequestTarget) {
      mainPage.doUpdOrders(target)
    }
    def onError(target: AjaxRequestTarget) {}
	    override protected def getAjaxCallDecorator() = BlockUIBehavior()
    override protected def onConfigure() = {
      setVisibilityAllowed(enableSaveBtn) //@ToDo - set visibility based on requirement
      setEnabled(enableSaveBtn)
    }
  } //end of stkOrdSave
  stkOrdCorrSave.setOutputMarkupId(true)
	stkOrdWMC.add(stkOrdCorrSave)*/

  val stkOrdCorrSaveOnClick = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} StocOrderCorr save button clicked started.")
    mainPage.doUpdOrders(target)
    log.info(s"${RootAppConstants.TRANS_END} StocOrderCorr save button clicked ended.")
  }
  val stkOrdCorrSaveSettings = MSCompSettings(() => { enableSaveBtn }, () => { enableSaveBtn })
  var stkOrdCorrSave = MSAjaxLink("StkOrdCorrSave", stkOrdCorrSaveOnClick, (target: AjaxRequestTarget) => {}, stkOrdWMC, toolTip = "Save")(stkOrdCorrSaveSettings)
  stkOrdCorrSave.setOutputMarkupId(true)
  stkOrdWMC.add(stkOrdCorrSave)
  //#W6E  

  //#W6S	
  /*	var stkOrdCorrDisable =  new MSAjaxLink("StkOrdCorrDisable") {
    def onClick(target: AjaxRequestTarget) {
    } //end of onClick
    def onError(target: AjaxRequestTarget) {}

    override protected def onConfigure() = {

	      
	       * 4 ,7 and 8 can read and write; 3 can only read 
	       
      if (mainPage.stkOrdCorrUserRole == UserRole.FULLACCESS) {
        setVisibilityAllowed(!enableOrderBtn)
        setEnabled(false)
      } else {
        setVisibilityAllowed(enableOrderBtn)
        setEnabled(false)
      }
    }
  } //end of btnCancelArt
  stkOrdCorrDisable.setOutputMarkupId(true)
	stkOrdWMC.add(stkOrdCorrDisable)*/

  val stkOrdCorrDisableOnClick = (target: AjaxRequestTarget) => {}
  val stkOrdCorrDisableSettings = MSCompSettings(() => { if (mainPage.stkOrdCorrUserRole == UserRole.FULLACCESS) !enableOrderBtn else enableOrderBtn }, () => { false })
  var stkOrdCorrDisable = MSAjaxLink("StkOrdCorrDisable", stkOrdCorrDisableOnClick, (target: AjaxRequestTarget) => {}, stkOrdWMC, toolTip = "Stock Order Correction")(stkOrdCorrDisableSettings)
  stkOrdCorrDisable.setOutputMarkupId(true)
  stkOrdWMC.add(stkOrdCorrDisable)
  //#W6E		

  //#W6S	
  /*	var stkOrdCorr =  new MSAjaxLink("StkOrdCorr") {
    def onClick(target: AjaxRequestTarget) {
      log.debug("Stock Order Order button Clicked........")
      mainPage.socPanel.blnGREdit = true
      setOrdCorrBtnStatus(false, target)
      target.add(mainPage.socPanel.mainwmc)

	    	
    } //end of onClick

    def onError(target: AjaxRequestTarget) {}

    override protected def onConfigure() = {
	      
	       * 4 ,7 and 8 can read and write; 3 can only read 
	       
      if (mainPage.stkOrdCorrUserRole == UserRole.FULLACCESS) {
        setVisibilityAllowed(enableOrderBtn)
        setEnabled(true)
      } else {
        setVisibilityAllowed(!enableOrderBtn)
        setEnabled(false)
      }
    }
	  override protected def getAjaxCallDecorator() = BlockUIBehavior()    
  } //end of stkOrdOrder

  stkOrdCorr.setOutputMarkupId(true)
	stkOrdWMC.add(stkOrdCorr)*/

  val stkOrdCorrOnClick = (target: AjaxRequestTarget) => {
    log.debug("Stock Order Order button Clicked........")
    log.info(s"${RootAppConstants.TRANS_BEGIN} StocOrderCorr order button clicked started.")
    mainPage.socPanel.blnGREdit = true
    setOrdCorrBtnStatus(false, target)
    log.info(s"${RootAppConstants.TRANS_END} StocOrderCorr order button clicked ended.")
    target.add(mainPage.socPanel.mainwmc)
  }
  val stkOrdCorrSettings = MSCompSettings(() => {
    if (mainPage.stkOrdCorrUserRole == UserRole.FULLACCESS) enableOrderBtn else !enableOrderBtn
  }, () => { if (mainPage.stkOrdCorrUserRole == UserRole.FULLACCESS) true else false })

  var stkOrdCorr = MSAjaxLink("StkOrdCorr", stkOrdCorrOnClick,  (target: AjaxRequestTarget) => {}, stkOrdWMC, toolTip = "Stock Order Correction")(stkOrdCorrSettings)
  stkOrdCorr.setOutputMarkupId(true)
  stkOrdWMC.add(stkOrdCorr)
  //#W6E

  //#W6S
  /*var stkOrdRefresh = new MSAjaxLink("StkOrdCorrRefresh") {
    def onClick(target: AjaxRequestTarget) {
      log.debug("Refresh button Clicked........")
      mainPage.doRefresh(target)
    }
    def onError(target: AjaxRequestTarget) {}
	    //override protected def getAjaxCallDecorator() = BlockUIBehavior()
	    This behavior is added to show the pop-up warning message when there is a change in data
	    *  and refreshing the screen with Refresh Button
	     
    override protected def getAjaxCallDecorator = {
      var btnSaveMarkup = getSaveMarkupId
      val confirmMsg = mainPage.getKeyVal("doYouWantToContinue")
      val res = new AjaxCallDecorator() {
        override def decorateScript(c: Component, script: CharSequence): CharSequence = {
          " if(( document.getElementById('" + btnSaveMarkup + "')!= null " +
            "&& !document.getElementById('" + btnSaveMarkup + "').disabled " +
            " ) " +
            "&& !confirm('" + confirmMsg + "')" +
            " ) " +
            " {return false;}" +
            "else {$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"../.././img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}" + script
        }
        override def decorateOnSuccessScript(comp: Component, script: CharSequence): CharSequence = { "$.unblockUI();" + script }
        override def decorateOnFailureScript(comp: Component, script: CharSequence): CharSequence = { "$.unblockUI();" + script }
      } //end of AjaxCallDecorator
      res
    } // end of getAjaxCallDecorator    	    
    override protected def onConfigure() = {
      //setVisibilityAllowed(!enableExport)
      //		    setVisibilityAllowed(enableRefreshBtn)
      //		    setEnabled(true)

      /*
	       * 4 ,7 and 8 can read and write; 3 can only read 
	       */
      if (mainPage.stkOrdCorrUserRole == UserRole.FULLACCESS) {
        setVisibilityAllowed(enableRefreshBtn)
        setEnabled(true)
      } else {
        setVisibilityAllowed(enableRefreshBtn)
        setEnabled(false)
      }
    }
  }
  stkOrdRefresh.setOutputMarkupId(true)
	stkOrdWMC.add(stkOrdRefresh)*/

  var stkOrdRefreshOnClick = (target: AjaxRequestTarget) => {
    log.debug("Refresh button Clicked........")
    log.info(s"${RootAppConstants.TRANS_BEGIN} StocOrderCorr refresh clicked started.")
    mainPage.doRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} StocOrderCorr refresh clicked ended.")
  } //end of onClick

  def stkOrdRefreshACL = new AjaxCallListener {
    var btnSaveMarkup = getSaveMarkupId
    val confirmMsg = mainPage.getKeyVal("doYouWantToContinue")
    override def getPrecondition(comp: Component): CharSequence = {
      " if(( document.getElementById('" + btnSaveMarkup + "')!= null " +
        "&& !document.getElementById('" + btnSaveMarkup + "').disabled " +
        " ) " +
        "&& !confirm('" + confirmMsg + "')" +
        " ) " +
        " {return false;}"
    }
  }
  val stkOrdRefreshSetting = MSCompSettings(() => { enableRefreshBtn }, () => { if (mainPage.stkOrdCorrUserRole == UserRole.FULLACCESS) true else false })
  var stkOrdRefresh = MSAjaxLink("StkOrdCorrRefresh", stkOrdRefreshOnClick,  (target: AjaxRequestTarget) => {},stkOrdWMC,toolTip = "Refresh")(MSAjaxSettings(stkOrdRefreshACL, stkOrdRefreshSetting))
  stkOrdRefresh.setOutputMarkupId(true)
  stkOrdWMC.add(stkOrdRefresh)
  //#W6E

	

  /* To enable/disable the save button */
  override def setSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
    this.enableSaveBtn = isSaveReq
    target.add(stkOrdWMC)
  } //end of setSaveEnabled	

  	
  /* To enable/disable the order button */
  override def setOrdCorrBtnStatus(isOrderReq: Boolean, target: AjaxRequestTarget) = {
    this.enableOrderBtn = isOrderReq
    target.add(stkOrdWMC)
  } //end of setOrderBtnStatus

  /* To enable/disable the refresh button */
  override def setRefreshBtnStatus(isRefreshReq: Boolean, target: AjaxRequestTarget) = {
    this.enableRefreshBtn = isRefreshReq
    target.add(stkOrdWMC)
  } //end of setRefreshBtnStatus

	
  /* To enable/disable the save button */
  override def setBtnVisibility(isArtView: Boolean, target: AjaxRequestTarget) = {
    this.isArtBlockVisible = isArtView
    target.add(stkOrdWMC)

  } //end of setSaveEnabled

  /* To get he save button markupid*/
  override def getSaveMarkupId = { stkOrdCorrSave.getMarkupId() }

  def buttonSave = {
    if (enableSaveBtn) stkOrdCorrSave else stkOrdCorrSaveDisable

  }

}//end of StockOrderCorrButtonPanel