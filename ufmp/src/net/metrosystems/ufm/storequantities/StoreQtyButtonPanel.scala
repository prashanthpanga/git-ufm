package net.metrosystems.ufm.storequantities

import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.link.PopupSettings
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.markup.html.link.Link
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.attributes.AjaxCallListener
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.web.component.util.MSCompSettings
import scala.collection.mutable.HashMap
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.DateUtil

class StoreQtyButtonPanel(id: String, mainPage: StoreQtyScreen) extends StoreQtyButtonAction(id) {

  /* Button form */
  val storeQtyButtonForm = new Form("storeqtybuttonform")
  this.add(storeQtyButtonForm)
  this.setOutputMarkupId(true)
  storeQtyButtonForm.setOutputMarkupId(true)

  /* To set the visibility of the button panel and  
	 * if required individual buttons  
	 */
  var isDataExists = (mainPage.masterLbOrds != null && mainPage.masterLbOrds.size > 0)
  var isArtBlockVisible = true

  var enableSaveBtn = false
  var enableRel1Btn = (if (mainPage.blnOrdQty1Exists  && DateUtil.isSameDay(mainPage.selFLEnty.ordDay,DateUtil.getDate (mainPage.dtFormat.format(DateUtil.getCurrentDate())))) true else false) && mainPage.ReleaseButtonStatus 
  var enableRel2Btn = if (mainPage.blnOrdQty2Exists && !mainPage.blnRlease2Status && !mainPage.blnHistoryOrdDate
    && !mainPage.blnCutOffTime2 && (mainPage.blnCutOffTime1 || mainPage.blnRlease1Status)) true else false
  var enableRefreshBtn = true
  var enableReportBtn = true
  var isOrdersExists = false

	
  var blnSaveClick = false

	
  /* Container to hold the button components for stock order */
  val storeQtyWMC = new WebMarkupContainer("storeqtywmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDataExists)
    }
  } //end of storeQtyWMC  

  storeQtyWMC.setOutputMarkupId(true)
  storeQtyWMC.setOutputMarkupPlaceholderTag(true)
  storeQtyButtonForm.add(storeQtyWMC)

  //#W6S
  /* Adding buttons to the button Panel */
  /*  var storeQtySaveDisable = new MSAjaxLink("StoreQtySaveDisable") {
    def onClick(target: AjaxRequestTarget) {
    }
    def onError(target: AjaxRequestTarget) {}
    override protected def onConfigure() = {
      setVisibilityAllowed(!enableSaveBtn)
      setEnabled(false)
    }
  } //end of storeQtySaveDisable
  storeQtySaveDisable.setOutputMarkupId(true)
	storeQtyWMC.add(storeQtySaveDisable)*/
  val storeQtySaveDisableOnClick = (target: AjaxRequestTarget) => {}
  val storeQtySaveDisableSettings = MSCompSettings(() => { !enableSaveBtn }, () => { false })
  var storeQtySaveDisable = MSAjaxLink("StoreQtySaveDisable", storeQtySaveDisableOnClick,(target: AjaxRequestTarget) => {} ,storeQtyWMC,toolTip = "Save")(storeQtySaveDisableSettings)
  storeQtySaveDisable.setOutputMarkupId(true)
  storeQtyWMC.add(storeQtySaveDisable)
  //#W6E	

  //#W6S
  /* Adding buttons to the button Panel */
  /*	var storeQtySave = new MSAjaxLink("StoreQtySave") {

    def onClick(target: AjaxRequestTarget) {
      println(" blnSaveClick :" + blnSaveClick)
	     call doSave operation 
      if (!blnSaveClick) {
        blnSaveClick = true
        mainPage.doSave(target)
      }

    }
    def onError(target: AjaxRequestTarget) {}
	    override protected def getAjaxCallDecorator() = BlockUIBehavior()
    override protected def onConfigure() = {
      setVisibilityAllowed(enableSaveBtn)
      setEnabled(enableSaveBtn)
    }
  } //end of storeQtySave
  storeQtySave.setOutputMarkupId(true)
	storeQtyWMC.add(storeQtySave)*/
  val storeQtySaveOnClick = (target: AjaxRequestTarget) => {
    /*call doSave operation*/
    if (!blnSaveClick) {
      blnSaveClick = true
      mainPage.doSave(target)
    }
  }
  val storeQtySaveSettings = MSCompSettings(() => { enableSaveBtn }, () => { enableSaveBtn })
  var storeQtySave = MSAjaxLink("StoreQtySave", storeQtySaveOnClick,(target: AjaxRequestTarget) => {} ,storeQtyWMC,toolTip = "Save")(storeQtySaveSettings)
  storeQtySave.add(new AttributeModifier("class", "storeQtySave"))
  storeQtySave.setOutputMarkupId(true)
  val buttonSave = if (storeQtySave.isEnabled()) storeQtySave else storeQtySaveDisable
  //#W6E

  //#W6S
  /* Adding release1 disable button to the button Panel */
  /*	var rel1Disable =  new MSAjaxLink("StoreQtyRel1Disable") {
    def onClick(target: AjaxRequestTarget) {

      //mainPage.doRelease1(target)

    } //end of onClick
    def onError(target: AjaxRequestTarget) {}

    override protected def onConfigure() = {

      /*
	       * 4 ,7 and 8 can read and write; 3 can only read 
	       */
      if (mainPage.sqUserRole == UserRole.FULLACCESS) {
        setVisibilityAllowed(!enableRel1Btn)
        setEnabled(false)
      } else {
        setVisibilityAllowed(!enableRel1Btn)
        setEnabled(false)
      }
    }
  } //end of rel1Disable
  rel1Disable.setOutputMarkupId(true)
	storeQtyWMC.add(rel1Disable)*/
  val rel1DisableOnClick = (target: AjaxRequestTarget) => {}
  val rel1DisableSettings = MSCompSettings(() => { if (mainPage.sqUserRole == UserRole.FULLACCESS) !enableRel1Btn else enableRel1Btn }, () => { false })
  var rel1Disable = MSAjaxLink("StoreQtyRel1Disable", rel1DisableOnClick, (target: AjaxRequestTarget) => {},storeQtyWMC,toolTip = "StoreQtyRelease")(rel1DisableSettings)
  rel1Disable.setOutputMarkupId(true)
  storeQtyWMC.add(rel1Disable)
//#W6E

  /* Adding release1 button to the button Panel */
  //#W6S
  /*	var rel1 =  new MSAjaxLink("StoreQtyRel1") {
    var blnRel1Click = false
    def onClick(target: AjaxRequestTarget) {
      log.debug("Store Quantity Release1 button Clicked........")
      /*call doRelease1 operation*/
      if (!blnRel1Click) {
        blnRel1Click = true
        mainPage.doRelease1(target)
      }
    } //end of onClick

    def onError(target: AjaxRequestTarget) {}

    override protected def onConfigure() = {
      /*
	       * 4 ,7 and 8 can read and write; 3 can only read 
	       */
      if (mainPage.sqUserRole == UserRole.FULLACCESS) {
        setVisibilityAllowed(enableRel1Btn)
        setEnabled(true)
      } else {
        setVisibilityAllowed(enableRel1Btn)
        setEnabled(false)
      }
    }
    /* QC 18259 - Confirmation messages implemented for Release*/
    //override protected def getAjaxCallDecorator() = new BlockUIDecorator(true)    
    /* To get the confirmation dialog before export and on Ok also shows the wait cursor */
    override def getAjaxCallDecorator(): IAjaxCallDecorator = {
      return new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
        override def preDecorateScript(script: CharSequence): CharSequence = {
          var conMsg = mainPage.getKeyVal("areYouSureDoYouWantToExport")
          "if(!confirm('" + conMsg + "')) {return false;}" +
            "else {$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"../.././img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}" + script
        }
        override def decorateOnSuccessScript(comp: Component, script: CharSequence): CharSequence = {
          "$.unblockUI();" + script
        }
        override def decorateOnFailureScript(comp: Component, script: CharSequence): CharSequence = {
          "$.unblockUI();" + script
        }
      };
    } //end of getAjaxCallDecorator	  
  } //end of rel1
*/

  var rel1OnClick = (target: AjaxRequestTarget) => {
    log.debug("Store Quantity Release1 button Clicked........")
    /*call doRelease1 operation*/
    mainPage.doRelease1(target)
  } //end of onClick

  def relACL = new AjaxCallListener {
    override def getPrecondition(comp: Component): CharSequence = {
      var conMsg = mainPage.getKeyVal("areYouSureDoYouWantToExport")
      "if(!confirm('" + conMsg + "')) {return false;}"
    }
  }

  val rel1Setting = MSCompSettings(() => { enableRel1Btn }, () => {if ( mainPage.sqUserRole == UserRole.FULLACCESS ) true else false})

  var rel1 = MSAjaxLink("StoreQtyRel1", rel1OnClick, (target: AjaxRequestTarget) => {},storeQtyWMC,toolTip = "StoreQtyRelease")(MSAjaxSettings(relACL, rel1Setting))
  rel1.setOutputMarkupId(true)
  storeQtyWMC.add(rel1)

//    var rel2Disable =  new MSAjaxLink("StoreQtyRel2Disable") {
//	    def onClick(target: AjaxRequestTarget) {
//	    }//end of onClick
//	    def onError(target: AjaxRequestTarget) {}
//	    
//	    override protected def onConfigure() = {	    	
//
//	      
//	       // 4 ,7 and 8 can read and write; 3 can only read 
//	       
//	      if ( mainPage.sqUserRole == UserRole.FULLACCESS ) {
//		        setVisibilityAllowed(!enableRel2Btn)
//		    	setEnabled(false)
//		    }else {
//		      setVisibilityAllowed(!enableRel2Btn)
//		      setEnabled(false)
//		    }		    
//		  }    
//	}//end of rel2Disable
//	rel2Disable.setOutputMarkupId(true)
//	storeQtyWMC.add(rel2Disable)
  
  /* Adding release2 button to the button Panel */
  val rel2OnClick = (target: AjaxRequestTarget) => {
    var blnRel2Click = false
    log.debug("Store Quantity Release2 button Clicked........")
    /*call doRelease2 operation*/
    if (!blnRel2Click) {
      blnRel2Click = true
      //mainPage.doRelease2(target)
    }
  }
  val rel2Settings = MSCompSettings(() => { if (mainPage.sqUserRole == UserRole.FULLACCESS) enableRel2Btn else enableRel2Btn }, () => { if (mainPage.sqUserRole == UserRole.FULLACCESS) true else false })
  //var rel2 = MSAjaxLink("StoreQtyRel2", rel2OnClick, storeQtyWMC)(MSAjaxSettings(relACL,rel2Settings))
  

val rel2DisableOnClick = (target: AjaxRequestTarget) => {}
//val rel2Disable = MSAjaxLink("StoreQtyRel2Disable", rel2DisableOnClick, storeQtyWMC)(MSCompSettings(() => !enableRel2Btn, () => false))

  //#W6E 
      /*
	 Adding release2 button to the button Panel 
  var rel2 = new MSAjaxLink("StoreQtyRel2") {
    var blnRel2Click = false
    def onClick(target: AjaxRequestTarget) {
      log.debug("Store Quantity Release2 button Clicked........")
	    	call doRelease2 operation 
      if (!blnRel2Click) {
        blnRel2Click = true
        mainPage.doRelease2(target)
      }

    } //end of onClick

    def onError(target: AjaxRequestTarget) {}

    override protected def onConfigure() = {
      /*
	       * 4 ,7 and 8 can read and write; 3 can only read 
	       */
      if (mainPage.sqUserRole == UserRole.FULLACCESS) {
        setVisibilityAllowed(enableRel2Btn)
        setEnabled(true)
      } else {
        setVisibilityAllowed(enableRel2Btn)
        setEnabled(false)
      }
    }
    /* QC 18259 - Confirmation messages implemented for Release*/
    //override protected def getAjaxCallDecorator() = new BlockUIDecorator(true)    
    /* To get the confirmation dialog before export and on Ok also shows the wait cursor */
    override def getAjaxCallDecorator(): IAjaxCallDecorator = {
      return new AjaxPreprocessingCallDecorator(super.getAjaxCallDecorator()) {
        override def preDecorateScript(script: CharSequence): CharSequence = {
          var conMsg = mainPage.getKeyVal("areYouSureDoYouWantToExport")
          "if(!confirm('" + conMsg + "')) {return false;}" +
            "else {$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"../.././img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}" + script
        }
        override def decorateOnSuccessScript(comp: Component, script: CharSequence): CharSequence = {
          "$.unblockUI();" + script
        }
        override def decorateOnFailureScript(comp: Component, script: CharSequence): CharSequence = {
          "$.unblockUI();" + script
        }
      };
    } //end of getAjaxCallDecorator	    
  } //end of stkOrdOrder

  rel2.setOutputMarkupId(true)
  storeQtyWMC.add(rel2)

  //#W6S  
  /* Adding store quantity refresh button to the button Panel */
  /*	var storeQtyRefresh = new MSAjaxLink("StoreQtyRefresh") {
    def onClick(target: AjaxRequestTarget) {
      log.debug("Refresh button Clicked........")
      val resultMap = HashMap(mainPage.masterLbOrds map { ele => (ele.avg, (ele.buyingBdlQty, ele.isPromotionActive, ele.klbm, ele.vkSellPrice, ele.vkSellPriceDD1, ele.vkSellPriceDD2, ele.taxClass, ele.hklBez, ele.va, ele.isSplitAllowed, ele.maxSplitAtArtLevel, ele.storeStock, ele.openDelQtyCurrMonth, ele.openDelQtyNextMonth)) }: _*)
      mainPage.doRefresh(target, resultMap)
    }
    def onError(target: AjaxRequestTarget) {}
	    //override protected def getAjaxCallDecorator() = BlockUIBehavior()
	    This behavior is added to show the pop-up warning message when there is a change in data
	    *  and refreshing the screen with Refresh Button
	    */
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
      setVisibilityAllowed(enableRefreshBtn)
      setEnabled(true)

      /*
	       * 4 ,7 and 8 can read and write; 3 can only read 
	       */
      if (mainPage.sqUserRole == UserRole.FULLACCESS) {
        setVisibilityAllowed(enableRefreshBtn)
        setEnabled(true)
      } else {
        setVisibilityAllowed(enableRefreshBtn)
        setEnabled(false)
      }
    }
  }
  storeQtyRefresh.setOutputMarkupId(true)
	storeQtyWMC.add(storeQtyRefresh)*/

  var storeQtyRefreshOnClick = (target: AjaxRequestTarget) => {
    log.debug("Refresh button Clicked........")
    log.info(s"${RootAppConstants.TRANS_BEGIN} StoreQty refresh process started")
    val resultMap = HashMap(mainPage.masterLbOrds map { ele => (ele.avg, (ele.buyingBdlQty, ele.isPromotionActive, ele.klbm, ele.vkSellPrice, ele.vkSellPriceDD1, ele.vkSellPriceDD2, ele.taxClass, ele.hklBez, ele.va, ele.isSplitAllowed, ele.maxSplitAtArtLevel, ele.storeStock, ele.openDelQtyCurrMonth, ele.openDelQtyNextMonth)) }: _*)
    mainPage.doRefresh(target,resultMap,true)
    log.info(s"${RootAppConstants.TRANS_END} StoreQty refresh process ended")
  } //end of onClick

  def storeQtyRefreshACL = new AjaxCallListener {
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
  val storeQtyRefreshSetting = MSCompSettings(() => { enableRefreshBtn }, () => {if ( mainPage.sqUserRole == UserRole.FULLACCESS ) true else false})
  var storeQtyRefresh = MSAjaxLink("StoreQtyRefresh", storeQtyRefreshOnClick,(target: AjaxRequestTarget) => {}, storeQtyWMC,toolTip = "Refresh")(MSAjaxSettings(storeQtyRefreshACL, storeQtyRefreshSetting))
  storeQtyRefresh.setOutputMarkupId(true)
  storeQtyWMC.add(storeQtyRefresh)
  //#W6E

  //#W6S
  /* Adding store quantity report disable button to the button Panel */
  /*	var storeQtyReportDisable = new MSAjaxLink("StoreQtyReportDisable") {
    def onClick(target: AjaxRequestTarget) {
      //mainPage.doArtDCRefresh(target)
    }
    def onError(target: AjaxRequestTarget) {}
	    override protected def getAjaxCallDecorator() = BlockUIBehavior()

    override protected def onConfigure() = {
      setVisibilityAllowed(!enableReportBtn)
      setEnabled(false)
    }
  }
  storeQtyReportDisable.setOutputMarkupId(true)
	storeQtyWMC.add(storeQtyReportDisable)	*/

  var sqrDisableOnClick = (target: AjaxRequestTarget) => {
    //mainPage.doArtDCRefresh(target)
  } //end of onClick

  val sqrDisableSetting = MSCompSettings(() => { !enableReportBtn }, () => {false})
  var sqrDisable = MSAjaxLink("StoreQtyReportDisable", sqrDisableOnClick,(target: AjaxRequestTarget) => {}, storeQtyWMC,toolTip = "Report")(sqrDisableSetting)
  sqrDisable.setOutputMarkupId(true)
  storeQtyWMC.add(sqrDisable)
  //#W6E	

  /* Adding store quantity report disable button to the button Panel */
  /* Using the Link component, as AjaxLink does not opens a new window*/
  var storeQtyReport = new Link("StoreQtyReport") {

    def onClick() {
      log.debug("Report button Clicked........")
      mainPage.doReport()
    }

    override def onConfigure() = {
      setVisibilityAllowed(enableReportBtn)
      setEnabled(true)
    }
  }

  /* Sets the pop up settings*/
  var popupSett = new PopupSettings("_storereport", PopupSettings.RESIZABLE | PopupSettings.SCROLLBARS)
  popupSett.setHeight(1200)
  popupSett.setWidth(1000)
  storeQtyReport.setPopupSettings(popupSett)

  /* Sets the target as blank, so that it opens in a new window*/
  storeQtyReport.add(AttributeModifier.replace("target", "_blank"));
  storeQtyReport.setOutputMarkupId(true)
  storeQtyWMC.add(storeQtyReport)

  /* To enable/disable the save button */
  override def setSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
    this.enableSaveBtn = isSaveReq
    target.add(storeQtyWMC)
  } //end of setSaveEnabled	

  /* To enable/disable the order button */
  override def setRelease1BtnStatus(isRelease1Req: Boolean, target: AjaxRequestTarget) = {
    this.enableRel1Btn = isRelease1Req
    target.add(storeQtyWMC)
  } //end of setRelease1BtnStatus

  /* To enable/disable the order button */
  override def setRelease2BtnStatus(isRelease2Req: Boolean, target: AjaxRequestTarget) = {
    this.enableRel2Btn = isRelease2Req
    target.add(storeQtyWMC)
  } //end of setRelease2BtnStatus	

  /* To enable/disable the refresh button */
  override def setRefreshBtnStatus(isRefreshReq: Boolean, target: AjaxRequestTarget) = {
    this.enableRefreshBtn = isRefreshReq
    target.add(storeQtyWMC)
  } //end of setRefreshBtnStatus

  /* To enable/disable the save button */
  override def setBtnVisibility(isArtView: Boolean, target: AjaxRequestTarget) = {
    this.isArtBlockVisible = isArtView
    target.add(storeQtyWMC)

  } //end of setSaveEnabled

  /*  set save btn click status to true/false to avoid multiple click event action  */
  override def setSaveBtnClickStatus(isSaveClickReq: Boolean) = {
    this.blnSaveClick = isSaveClickReq
    // target.add(storeQtyWMC)
  } //end of setSaveEnabled		

  /* To get he save button markupid*/
  override def getSaveMarkupId = { storeQtySave.getMarkupId() }

}//end of StockOrderCorrButtonPanel