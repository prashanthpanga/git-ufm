package net.metrosystems.ufm.stockassignment

import org.apache.wicket.Component
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.attributes.AjaxCallListener
import net.metrosystems.base.web.component.util.MSAjaxSettings
import net.metrosystems.base.util.UFMLogger
import StockAssignButtonPanel.log
import net.metrosystems.base.web.behavior.KeyBehavior
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.behavior.ConfirmationListener
import net.metrosystems.base.web.RootAppConstants
import scala.collection.mutable.ListBuffer

object StockAssignButtonPanel {
	val log = UFMLogger.namedLog(classOf[StockAssignButtonPanel].getCanonicalName())	
}

class StockAssignButtonPanel(id: String, mainPage: StockAssignmentScreen) extends StockAssignButtonAction(id) {

  /* Button form */
  val btnPanelForm = new Form("StockAssButtonForm")
  this add (btnPanelForm)
  this.setOutputMarkupId(true)
  btnPanelForm.setOutputMarkupId(true)

  /* To set the visibility of the buttons, 
	 * currently we are using one variable for all buttons, 
	 * if required individual variables can be maintained */

  var isDataExists = (mainPage.masterArtDcStList != null && mainPage.masterArtDcStList.size > 0)
  var isArtDCBlockVisible = true

  var enableExport = if(mainPage.ws_Export && mainPage.pushthrough) false else true
  var enableCalculate = false
  var enableArtDcSaveStatus = false
  var enableStoreSaveStatus = false
  var enableAddArt = if(mainPage.pushthrough) false else true
  var enableStockOrdReq = false
  var enableRecalc: Boolean = _
  var enableStoreRefresh =true
  var enableKeyDist:Boolean = _
  var enableAllArtExchange: Boolean = _

  enableRecalc = (mainPage.masterArtDcStList.filter(_.quantityGap < 0).size > 0 ||
    mainPage.stockAssignArtList.mixedArtList(mainPage.masterArtDcStList.to[ListBuffer])
    .filter(_.isNegativeRemStockExist).size > 0)
    enableRecalc = if(mainPage.pushthrough) false else if(mainPage.isHistoryData) false else enableRecalc
    
   enableAllArtExchange = (mainPage.masterArtDcStList.filter(ele => ele.wishQty > 0 && !ele.getChangeType().toString().equalsIgnoreCase("ADD")).size > 0
    && !mainPage.isHistoryData && mainPage.masterArtDcStList.filter(_.quantityGapForDisplay() < 0).size > 0 && (mainPage.autoArtNo==false) && !mainPage.pushthrough)
    
   enableKeyDist=  (mainPage.stockAssignArtList._masterList.filter ( x => x.dcEntities.filter ( x => x.quantityGap>0 ).size>0 ).size>0)
   enableKeyDist = if(mainPage.pushthrough) false else if(mainPage.isHistoryData) false else enableKeyDist
  /* Container to hold the button components for Article and Dc block */
  val artWMC = new WebMarkupContainer("artwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDataExists && isArtDCBlockVisible)
    }
  } //end of artWMC def 

  artWMC.setOutputMarkupId(true)
  artWMC.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(artWMC)
  

  /* Adding buttons to the button Panel */
  val artDcSaveDisableOnClick = (target: AjaxRequestTarget) => {
      val result = mainPage.doSaveArtDc(target)
  }
  val artDcSaveDisableMSCS = MSCompSettings(() => !enableArtDcSaveStatus,() => false)
  val artDcSaveDisable = MSAjaxLink("ArtDcSaveDisable", artDcSaveDisableOnClick, doErrorFunc, artWMC, toolTip = "Save")(artDcSaveDisableMSCS)
  artDcSaveDisable.setOutputMarkupId(true)

  val artDcSaveOnClick = (target: AjaxRequestTarget) => {
    var result = false
    if (mainPage.validate.isDataChangeAllowed(mainPage.getSelFilterEntity(), target)) {
      log.info(s"${RootAppConstants.TRANS_BEGIN} ArtDcSave process started.")
      result = mainPage.doSaveArtDc(target)
      log.info(s"${RootAppConstants.TRANS_END} ArtDcSave process ended.")
    }
  }
  //val artDcSaveMSCS = MSCompSettings(() => enableArtDcSaveStatus, () => enableArtDcSaveStatus)
  val artDcSave = MSAjaxLink("ArtDcSave", artDcSaveOnClick, doErrorFunc, artWMC, toolTip = "Save")(MSCompSettings(() => enableArtDcSaveStatus, () => enableArtDcSaveStatus))
  artDcSave.setOutputMarkupId(true)

  val artDcAddOnClick = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} AddArticle process started.")
    mainPage.doAddArticle(target)
    log.info(s"${RootAppConstants.TRANS_END} AddArticle process ended.")
  }
  val artDcAddMSCS = MSCompSettings(() => true, () => enableAddArt)
  val artDcAdd = MSAjaxLink("ArtDcAdd", artDcAddOnClick, doErrorFunc, artWMC, toolTip = "Add Article")(artDcAddMSCS)
  artDcAdd.setOutputMarkupId(true)

  val artDcExportOnClick = (target: AjaxRequestTarget) => {
    if (mainPage.validate.isDataChangeAllowed(mainPage.getSelFilterEntity(), target)) {
      log.info(s"${RootAppConstants.TRANS_BEGIN} Export process started.")
      mainPage.doExport(target)
      log.info(s"${RootAppConstants.TRANS_END} Export process ended.")
    }
  }
  val artDcExportMSCS = MSCompSettings(() => enableExport, () => true)
  val artDcExport = MSAjaxLink("ArtDcExport", artDcExportOnClick, doErrorFunc, artWMC, toolTip = "Export")(MSAjaxSettings(ConfirmationListener(mainPage, "areYouSureDoYouWantToExport"), artDcExportMSCS))
  artDcExport.setOutputMarkupId(true)

  val artDcExportDisableOnClick = (target: AjaxRequestTarget) => {}
  val artDcExportDisableMSCS = MSCompSettings(() => !enableExport, () => false)
  val artDcExportDisable = MSAjaxLink("ArtDcExportDisable", artDcExportDisableOnClick, doErrorFunc, artWMC, toolTip = "Export")(artDcExportDisableMSCS)
  artDcExportDisable.setOutputMarkupId(true)
  
  /*
   *UFM-285 allow recalc for all active items in one step
   * enable & disable
   *  */
  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
  val doRecalc = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} Recalc process started.")
    mainPage.doRecalc(target)
    log.info(s"${RootAppConstants.TRANS_END} Recalc process started.")
  }
  
  var recalcDisable = MSAjaxLink("ArtDcRecalcDisable", doDisableFunc, doErrorFunc, artWMC, toolTip = "Recalc For All")(MSCompSettings(() => !enableRecalc, () => false))
  var recalc = MSAjaxLink("ArtDcRecalc", doRecalc, doErrorFunc, artWMC, toolTip = "Recalc For All")(MSCompSettings(() => enableRecalc, () => enableRecalc))
  recalcDisable.setOutputMarkupId(true)
  recalc.setOutputMarkupId(true)

  def allArtExOnClick = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} ArtExchForAll process started.")
    mainPage.doArtExchForAll(target)
    log.info(s"${RootAppConstants.TRANS_END} ArtExchForAll process ended.")
  }
  
  val artExcForAllDisable = MSAjaxLink("AllArtExchangeDisable", doDisableFunc, doErrorFunc, artWMC, toolTip="Art Exchange For All")(MSCompSettings(() => !enableAllArtExchange, () => false))
  val artExcForAll = MSAjaxLink("AllArtExchange", allArtExOnClick, doErrorFunc, artWMC, toolTip="Art Exchange For All")(MSCompSettings(() => enableAllArtExchange, () => enableAllArtExchange))
  artExcForAllDisable.setOutputMarkupId(true)
  artExcForAll.setOutputMarkupId(true)

   val doKeyDist = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} Key Dist. process started.")
    mainPage.doKeyDist(target)
    log.info(s"${RootAppConstants.TRANS_END} Key Dist. process end.")
  }
   
    val keyDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val keyErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
  
  var keyDistDisable = MSAjaxLink("keyDistDisable", keyDisableFunc, keyErrorFunc, artWMC, toolTip = "KeyDist For All % Stores")(MSCompSettings(() => !enableKeyDist, () => false))
  var keyDist = MSAjaxLink("keyDist", doKeyDist, keyErrorFunc, artWMC, toolTip = "KeyDist For All % Stores")(MSCompSettings(() => enableKeyDist, () => enableKeyDist))
  keyDistDisable.setOutputMarkupId(true)
  keyDist.setOutputMarkupId(true)
  
  val artDcRefreshOnClick = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} Refresh process started.")
    mainPage.doArtDCRefresh(target)
    log.info(s"${RootAppConstants.TRANS_END} Refresh process ended.")
  } 
  val artDcRefresh = MSAjaxLink("ArtDcRefresh", artDcRefreshOnClick, doErrorFunc, artWMC, toolTip = "Refresh")
  artDcRefresh.setOutputMarkupId(true)
  artWMC.add(artDcRefresh)
  
  /*artWMC.add( MSAjaxLink("ArtDcRefresh",
    (target: AjaxRequestTarget) => {
       log.debug("Refresh")
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },artWMC,toolTip="Refresh"))*/
    
  var artDcShowStocOrdDisable = MSAjaxLink("ShowStockOrdDisable",
    (target: AjaxRequestTarget) => {
      log.debug("Show Stock Order Screen Disable")
    },(target: AjaxRequestTarget) => {
    },artWMC,toolTip="Go To SOS")(MSCompSettings(() => !enableStockOrdReq, () => false))
  artDcShowStocOrdDisable.setOutputMarkupId(true)
  artWMC.add(artDcShowStocOrdDisable)
  
  
  
  
  
    artWMC.add( MSAjaxLink("ShowVKPMDisable",
    (target: AjaxRequestTarget) => {
       log.debug("Show VKPM Disable")
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },artWMC,toolTip="Go To SPMS")(MSCompSettings(() => !enableExport, () => true)))
  
  
  var artDcShowStocOrd = MSAjaxLink("ShowStockOrd",
    (target: AjaxRequestTarget) => {
      log.debug("Show Stock Order Screen")      
      mainPage.stockAssignArtList.isArtListChanged match {
        case true  => {
          //mainPage.showInfo("stasSaveConfirmationMsg", target)
          if(mainPage.validate.isDataChangeAllowed(mainPage.getSelFilterEntity(), target)) {
            log.info("Data is changed in STAS to STOC operation and before moving to Stock Order Screen, the stas changes are saved successfully *******  ")
            if (mainPage.doSaveArtDc(target, true)) mainPage.doShowStockOrder(target)
            
          } 
        }
        case false =>  mainPage.doShowStockOrder(target)
               
      }      
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },artWMC,toolTip="Go To SOS")(MSCompSettings(() => enableStockOrdReq, () => true))
    
    artDcShowStocOrd.setOutputMarkupId(true)
  
    artWMC.add(artDcShowStocOrd)
    
    
    artWMC.add( MSAjaxLink("ShowVKPM",
    (target: AjaxRequestTarget) => {
      log.debug("Show VKPM Screen")
      mainPage.stockAssignArtList.isArtListChanged match {
        case true  => {
          //mainPage.showInfo("stasSaveConfirmationMsg", target)
          if(mainPage.validate.isDataChangeAllowed(mainPage.getSelFilterEntity(), target)) {
            log.info("Data is changed in STAS to STOC operation and before moving to Stock Order Screen, the stas changes are saved successfully *******  ")
            if (mainPage.doSaveArtDc(target, true)) mainPage.showVKPMScreen(target)
            
          } 
        }
        case false =>  mainPage.showVKPMScreen(target)
      }
      
   
    },(target: AjaxRequestTarget) => {
      //onAbort(target)
    },artWMC,toolTip="Go To SPMS")(MSCompSettings(() => enableExport, () => true)))
    
    
  
    
    
//    override protected def getAjaxCallDecorator() = new BlockUIDecorator(true)
    
   /* This behavior is added to show the pop-up warning message when there is a change in data
    *  and moving to the StockOrder view .    
    override protected def getAjaxCallDecorator = {
	  var btnSaveMarkup = artDcSave.getMarkupId()
	  val confirmMsg = mainPage.getKeyVal("doYouWantToSaveAndLeaveThePage")       
	  val res = new AjaxCallDecorator() {
	  override def decorateScript(c: Component, script: CharSequence): CharSequence = {
	          " if(( document.getElementById('" + btnSaveMarkup + "')!= null " +
	          "&& !document.getElementById('" + btnSaveMarkup + "').disabled " +
	          " ) " +
	          "&& !confirm('" + confirmMsg + "')" + 
	          " ) " +
	          " {return false;}" + 
		          "else {$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"../../.././img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}"  + script             
	        }        
	        override def decorateOnSuccessScript(comp: Component, script: CharSequence): CharSequence = { "$.unblockUI();" + script }
		    override def decorateOnFailureScript(comp: Component, script: CharSequence): CharSequence = { "$.unblockUI();" + script	}
	   }//end of AjaxCallDecorator
	   res
	 } // end of getAjaxCallDecorator */       
//  }
  
  
  /* Container to hold the button components for Store block */
  val storeWMC = new WebMarkupContainer("storewmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isDataExists && !isArtDCBlockVisible)
    }
  } //end of artWMC def 

  storeWMC.setOutputMarkupId(true)
  storeWMC.setOutputMarkupPlaceholderTag(true)
  btnPanelForm.add(storeWMC)

  /* Adding buttons to the button Panel */
//#W6S  
//  var storeSaveDisable = new MSAjaxLink("StoreSaveDisable") {
//    def onClick(target: AjaxRequestTarget) {
//      //mainPage.doSaveStore(target)
//    }
//    def onError(target: AjaxRequestTarget) {}
//    override protected def onConfigure() = {
//      setVisibilityAllowed(!enableStoreSaveStatus)
//      setEnabled(false)
//    }
//  } //end of btnOkArtPnl
  val storeSaveDisableOnClick = (target: AjaxRequestTarget) => {}
  val storeSaveDisable = MSAjaxLink("StoreSaveDisable", storeSaveDisableOnClick,doErrorFunc ,storeWMC, toolTip = "Save")(MSCompSettings(() => !enableStoreSaveStatus, () => false))
  storeSaveDisable.setOutputMarkupId(true)
//#W6E
  /* Adding buttons to the button Panel */
  var storeSave = MSAjaxLink("StoreSave",
    (target: AjaxRequestTarget) => {
      log.info(s"${RootAppConstants.TRANS_BEGIN} Store save process started.")
      if (mainPage.validate.isDataChangeAllowed(mainPage.getSelFilterEntity(), target)) {
      if (isStoreCalcDone) {
        /* Execute the save method and set the button status depending on the result
	         If save was successful the button can be disabled. therefore we negate the result of mainPage.doSaveStore 
	         Call the refresh to get the latest object/article entity from DB */
        val isStSaved = mainPage.doSaveStore(target)
        setStoreSaveBtnStatus(!isStSaved, target)
        if (isStSaved) { mainPage.doStoreRefresh(target) }
      } else {
       mainPage.showInfo("storesAssignQtyIsChanged", target)
      }
    }
    log.info(s"${RootAppConstants.TRANS_END} Store save process ended.")
    },
    (target: AjaxRequestTarget) => {},storeWMC,toolTip = "Save")(MSCompSettings(() => enableStoreSaveStatus, () => enableStoreSaveStatus))
  storeSave.setOutputMarkupId(true)
  storeWMC.add(storeSave)

  var storeCalc = MSAjaxLink("StoreCalc",
    (target: AjaxRequestTarget) => {
      log.info(s"${RootAppConstants.TRANS_BEGIN} Calcualtion process started.")
      mainPage.doCalculate(target, true)
      log.info(s"${RootAppConstants.TRANS_END} Calcualtion process ended.")
    },
    (target: AjaxRequestTarget) => {},storeWMC,toolTip="Calculate") (MSCompSettings(() => enableCalculate, () => true))
  storeCalc.setOutputMarkupId(true)
  storeWMC.add(storeCalc)

  var storeCalcDisable = MSAjaxLink("StoreCalcDisable",
    (target: AjaxRequestTarget) => {
      mainPage.doCalculate(target, true)
    },
    (target: AjaxRequestTarget) => {},storeWMC,toolTip="Calculate") (MSCompSettings(() => !enableCalculate, () => false))

    
  storeCalcDisable.setOutputMarkupId(true)
  storeWMC.add(storeCalcDisable)
//#W6S
//  var storeBackToArt = new MSAjaxLink("StoreBackToArt") {
//    def onClick(target: AjaxRequestTarget) {
//      if (mainPage.validate.isDataChangeAllowed(mainPage.getSelFilterEntity(), target)) {
//      if (isStoreCalcDone) {
//        /* To save the article if it is modified, before going back to article DC view */
//        if (mainPage.isStoreModified && mainPage.stockAssignArtList.getCurrentIndexArticle != null &&
//          mainPage.stockAssignArtList.getCurrentIndexArticle.isArtleUpdated()) {
//          mainPage.btnPanel.setStoreSaveBtnStatus(!mainPage.doSaveStore(target), target)
//        } //end of store save btn status check.
//
//        /* Display Article DC view */
//        mainPage.doBackToArt(target)
//      } else {
//        mainPage.showInfo("storesAssignQtyIsChanged", target)
//      }
//      } else {
//        /* Display Article DC view */
//        mainPage.doBackToArt(target)
//      }
//    } //end of onClick
//    def onError(target: AjaxRequestTarget) {}
//
//    /* This behavior is added to show the pop-up warning message when there is a change in data
//    *  and moving to the main page with back button
//    */
//    override protected def getAjaxCallDecorator = {
//      var btnStoreSaveMarkup = getStoreSaveMarkupId
//      var btnStoreCalcMarkup = getStoreCalcMarkupId
//      val confirmMsg =mainPage.getKeyVal("doYouWantToSaveAndLeaveThePage")
//      val res = new AjaxCallDecorator() {
//        override def decorateScript(c: Component, script: CharSequence): CharSequence = {
//          " if((( document.getElementById('" + btnStoreSaveMarkup + "')!= null " +
//            "&& !document.getElementById('" + btnStoreSaveMarkup + "').disabled " +
//            " ) " +
//            " ||( document.getElementById('" + btnStoreCalcMarkup + "')!= null " +
//            "&& !document.getElementById('" + btnStoreCalcMarkup + "').disabled " +
//            " )) " + "&& !confirm('" + confirmMsg + "')" +
//            " ) " +
//            " {return false;}" +
//            "else {$.blockUI({message: '<h1>&nbsp;&nbsp;<img src=\"../../.././img/throbber-slow.gif\" />&nbsp;&nbsp;&nbsp;</h1>'});}" + script
//        }
//        override def decorateOnSuccessScript(comp: Component, script: CharSequence): CharSequence = { "$.unblockUI();" + script }
//        override def decorateOnFailureScript(comp: Component, script: CharSequence): CharSequence = { "$.unblockUI();" + script }
//      } //end of AjaxCallDecorator
//      res
//    } // end of getAjaxCallDecorator    
//  } // end of storeBackToArt
  val storeBackToArtOnClick = (target: AjaxRequestTarget) => {
    log.info(s"${RootAppConstants.TRANS_BEGIN} BackToArt process started.")
      if (mainPage.validate.isDataChangeAllowed(mainPage.getSelFilterEntity(), target)) {
        if (isStoreCalcDone) {
          /* To save the article if it is modified, before going back to article DC view */
          if (mainPage.isStoreModified && mainPage.stockAssignArtList.getCurrentIndexArticle != null &&
            mainPage.stockAssignArtList.getCurrentIndexArticle.isArtleUpdated()) {
            mainPage.btnPanel.setStoreSaveBtnStatus(!mainPage.doSaveStore(target), target)
          } //end of store save btn status check.

          /* Display Article DC view */
          mainPage.doBackToArt(target)
        } else {
          mainPage.showInfo("storesAssignQtyIsChanged", target)
        }
      } else {
        /* Display Article DC view */
        mainPage.doBackToArt(target)
      }
    log.info(s"${RootAppConstants.TRANS_END} BackToArt process ended.")
    } //end of onClick
  val acl = new AjaxCallListener {
      var btnStoreSaveMarkup = getStoreSaveMarkupId
      var btnStoreCalcMarkup = getStoreCalcMarkupId
      val confirmMsg = mainPage.getKeyVal("doYouWantToSaveAndLeaveThePage")

      override def getPrecondition(comp: Component): CharSequence =
          " if((( document.getElementById('" + btnStoreSaveMarkup + "')!= null " +
            "&& !document.getElementById('" + btnStoreSaveMarkup + "').disabled " +
            " ) " +
            " ||( document.getElementById('" + btnStoreCalcMarkup + "')!= null " +
            "&& !document.getElementById('" + btnStoreCalcMarkup + "').disabled " +
            " )) " + "&& !confirm('" + confirmMsg + "')" +
            " ) " +
            " {return false;}"
  }
  val storeBackToArtAjaxSettings = MSAjaxSettings(acl)
  var storeBackToArt = MSAjaxLink("StoreBackToArt", storeBackToArtOnClick, doErrorFunc, storeWMC, toolTip = "Back to Art Screen")(storeBackToArtAjaxSettings)
  storeBackToArt.setOutputMarkupId(true)
//#W6E
//#W6S  
//  var storeRefresh = new MSAjaxLink("StoreRefresh") {
//    def onClick(target: AjaxRequestTarget) {
//      mainPage.doStoreRefresh(target)
//    }
//    def onError(target: AjaxRequestTarget) {}
//    override protected def getAjaxCallDecorator() = BlockUIBehavior()
//  }
//  storeRefresh.setOutputMarkupId(true)
//  storeWMC.add(storeRefresh)
  var storeRefreshOnClick = (target: AjaxRequestTarget) => {
     log.info(s"${RootAppConstants.TRANS_BEGIN} Store refresh process started.")
      mainPage.doStoreRefresh(target)
     log.info(s"${RootAppConstants.TRANS_END} Store refresh process ended.")
    }
  var storeRefresh = MSAjaxLink("StoreRefresh", storeRefreshOnClick, doErrorFunc,storeWMC,toolTip = "Refresh")(MSCompSettings(() => enableStoreRefresh, () => true))
  storeRefresh.setOutputMarkupId(true)
  //#W6E

  var storeRefreshDisableOnClick = (target: AjaxRequestTarget) => {log.info(" Store refresh is disabled due to art exchange data is not saved.")}
  var storeRefreshDisable = MSAjaxLink("StoreRefreshDisable", storeRefreshDisableOnClick, doErrorFunc,storeWMC,toolTip = "Refresh")(MSCompSettings(() => !enableStoreRefresh, () => false))
  storeRefreshDisable.setOutputMarkupId(true)
  
  override def setArtDcRecalc(isRecalc: Boolean, target: AjaxRequestTarget) = {
    this.enableRecalc = isRecalc
    target.add(artWMC)
    target.add(storeWMC)
  }
  
  override def setArtDcKeyDist(isRecalc: Boolean, target: AjaxRequestTarget) = {
    this.enableKeyDist = isRecalc
    target.add(artWMC)
    target.add(storeWMC)
  }

  override def setArtExchangeForAll(isArtExchange: Boolean, target: AjaxRequestTarget) = {
    this.enableAllArtExchange = isArtExchange
    target.add(artWMC)
    target.add(storeWMC)
  }
  
  /* To enable/disable the save button */
  override def setBtnVisibility(isArtDCView: Boolean, target: AjaxRequestTarget) = {
    this.isArtDCBlockVisible = isArtDCView
    target.add(artWMC)
    target.add(storeWMC)
  } //end of setSaveEnabled

  /* To enable/disable the save button */
  override def setExportBtnStatus(isExportReq: Boolean, target: AjaxRequestTarget) = {
    this.enableExport = isExportReq
    target.add(artWMC)
  } //end of setSaveEnabled

  /* To enable/disable the calc button */
  override def setCalcBtnStatus(isCalcReq: Boolean, target: AjaxRequestTarget) = {
    this.enableCalculate = isCalcReq
    target.add(storeWMC)
  } //end of setSaveEnabled

  /* To enable/disable the art dc save button */
  override def setArtDcSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
    this.enableArtDcSaveStatus = isSaveReq
    /* Initially the export button will be enabled if the data is not for history, after that 
		 * it negate with the save button status */
    this.enableExport = !(this.enableArtDcSaveStatus)
    this.enableRecalc = (mainPage.masterArtDcStList.filter(_.quantityGap < 0).size > 0 ||
    mainPage.stockAssignArtList.mixedArtList(mainPage.masterArtDcStList.to[ListBuffer])
    .filter(_.isNegativeRemStockExist).size > 0)
    enableRecalc = if(mainPage.pushthrough) false else if(mainPage.isHistoryData) false else enableRecalc    
    this.enableKeyDist=  mainPage.stockAssignArtList._masterList.flatMap { x => x.dcEntities.filter { x => x.quantityGap>0 } }.size>0
    enableKeyDist = if(mainPage.pushthrough) false else if(mainPage.isHistoryData) false else enableKeyDist
    target.add(artWMC)
  } //end of setSaveEnabled

  /* To enable/disable the art dc save button */
  override def setStocOrdReqBtnStatus(isOrdReq: Boolean, target: AjaxRequestTarget) = {
    this.enableStockOrdReq = isOrdReq
    target.add(artWMC)
  } //end of setSaveEnabled  

  /* To enable/disable the store save button */
  override def setStoreSaveBtnStatus(isSaveReq: Boolean, target: AjaxRequestTarget) = {
    this.enableStoreSaveStatus = isSaveReq
    target.add(storeWMC)
  } //end of setSaveEnabled

   override def setStoreRefreshBtnStatus(isArtEx: Boolean, target: AjaxRequestTarget) = {
    this.enableStoreRefresh = isArtEx
    target.add(storeWMC)
  }
   
  /* To enable/disable the add article button */
  override def setAddArticleBtnStatus(isAddArtReq: Boolean, target: AjaxRequestTarget) = {
    this.enableAddArt = isAddArtReq
    target.add(artWMC)
  } //end of setSaveEnabled
  
  override def setHistoryBtnStatus(isHistory: Boolean, target: AjaxRequestTarget) = {
    this.enableArtDcSaveStatus = !isHistory
    this.enableStoreSaveStatus = !isHistory
    this.enableAddArt = !isHistory
    this.enableExport = !isHistory
    this.enableStockOrdReq = !isHistory
    target.add(storeWMC); target.add(artWMC)
  }

  override def isStoreModified(): Boolean = storeSave.isVisible()

  override def isStoreCalcDone(): Boolean = !enableCalculate

  /**
   * To get he store panel save button markupid
   */
  override def getStoreSaveMarkupId = { storeSave.getMarkupId() }

  /**
   * To get he store panel calculation button markupid
   */
  override def getStoreCalcMarkupId = { storeCalc.getMarkupId() }
  /**
   * override behavior for F10 click
   * special usecase StockAssignment
   */
  def f10callbackFN = (target: AjaxRequestTarget) => {
    log.trace("f10 called ...")
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    target.appendJavaScript("""$.blockUI({message: '<h1>&nbsp;&nbsp;<img src="../.././img/throbber-slow.gif" />&nbsp;&nbsp;&nbsp;</h1>',timeout: 1000 });""")
    target.focusComponent(buttonSave)
    if (buttonSave.getParent() != null&&(buttonSave==artDcSave)) {
      target.add(buttonSave.getParent())
      target.add(buttonSave.getPage())
    }
    

    
    buttonSave.onClick(target)
    target.appendJavaScript("$.unblockUI();")
  }

  def buttonSave = {
    var button: MSAjaxLink[_] = null;

    if (isArtDCBlockVisible) {
      if (artDcSave.isEnabled()) {
        button = artDcSave
      } else
        button = artDcSaveDisable
    } else {
      if (storeSave.isEnabled()) {
        button = storeSave
      } else {
        button = storeSaveDisable
      }
    }
    button
  }
  override def onInitialize() {
    add(KeyBehavior(120, f10callbackFN))
    super.onInitialize()
  }

}//end of StockAssignButtonPanel