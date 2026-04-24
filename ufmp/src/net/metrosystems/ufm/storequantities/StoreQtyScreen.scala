package net.metrosystems.ufm.storequantities

import java.text.SimpleDateFormat
import java.util.{Calendar, Date}
import scala.annotation.serializable
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.mutable.{ArrayBuffer, HashMap, ListBuffer}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.model.Model
import org.apache.wicket.request.{IRequestCycle, IRequestHandler}
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import javax.servlet.http.HttpServletResponse
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.{RootApp, RootWebpage,RootAppConstants}
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.storequantities.comp.{StoreQtyPanel, StoreQtyYellowPanel}
import net.metrosystems.ufm.storequantities.entity.{FilterGlue, StoreQtyArticleEntity, StoreQtyGlue, StoreQtyInsUpdGlue, StoreQtySelectedFilterEntity}
import java.text.NumberFormat
import java.util.Locale
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.storequantities.comp.StoreQtyArtDetailsPanel
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue
import net.metrosystems.ufm.storequantities.entity.SQSalesInfoEntity
import net.metrosystems.ufm.storequantities.entity.SQSGSalesInfoEntity
import net.metrosystems.ufm.autoexport.AutoExport
import scala.concurrent._
import ExecutionContext.Implicits.global
import scala.util.Success
import scala.util.Failure
import net.metrosystems.ufm.autoexport.AutoExportDSD

class StoreQtyScreen (val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  log.debug("creating StoreQtyScreen")
  val filGlue = new FilterGlue() 
  var storeQtyGlue = new StoreQtyGlue()
  var storeQtyIUGlue = new StoreQtyInsUpdGlue()
  /* variables to Enable/Disable the Images */
  var filterImg = false
  var orderImg = false
  var modeImg = false
 /* Variables which will be used in onConfigure */
  var isOrdBlockVisible = false
  val sqUserRole =  getSQUserRole
  var lb:ListBuffer[String] = ListBuffer[String]() 
  var blnCutOffTime1 = false
  var blnCutOffTime2 = false
  /* Flag is to control multiple filter submission */
  var blnFilterSubmit = true
  val comsOrdNUm = RootApp.comsOrderBy
  var export: AutoExport = null
  var autoExpDSD: AutoExportDSD = null
 
   var tranEnd = ""
   val dtFormat = DateUtil.dateFormat
   val isMovieEnable = RootApp.considerMovieService
   val isMultipleDaysNR = RootApp.isMultipleDaysNR
   val futureAvlOrdDates = RootApp.sqsFutureDays.map(ele => dtFormat.format( ele))
   var storespliteDelDates =(true,false,false,false)
   var storeMultiSplit = false
   
/* 
  * Holds the Store Order Report data, that will be accessed in the Store Order 
  */
  // var lbReport = new ListBuffer[StkOrdReportDisplayEntity]
  val session = getSession().asInstanceOf[RootSession]

  var sqsMap=RootApp.sqsMap(session.userAssortments)
   /*  get store info */
   val storeMD   = RootApp.proxyMD.getStoreInfoMap() 
  /* 
   * Retrieve the selected filter entity from supplier communication screen on return
   */
  val preSelFlEnty =  new UFMUtils().getStockAssignFilter(session.userId())
  /* Show Title */
  def pageCaption: String =  getKeyVal("mainmenu_storeorderquantity")
  /* Title in Browser Bar */
  override def title =  getKeyVal("mainmenu_storeorderquantity")
  /* Button panel */ 
  def buttonPanel = getButtonPanel
  var btnPanel:StoreQtyButtonAction = null	
  
 /**
  *  To make the button panel call singleton 
  */
  def getButtonPanel(): StoreQtyButtonAction = {
	/* Check create an instance of button panel */
	log.debug("Create an instance of stock order button panel")
	if(btnPanel == null) btnPanel = new StoreQtyButtonPanel("buttonPanel", this)
	btnPanel
  }// end of getButtonPanel   
  
  /* Filter -- Yellow Panel */
  def yellowPanel = getYellowPanel
  var yelPanel:StoreQtyYellowPanel = null
  
 /**
  * To make the Yellow panel call singleton 
  */
  def getYellowPanel(): StoreQtyYellowPanel = {
	 if(yelPanel == null) { yelPanel = new StoreQtyYellowPanel("yellowPanel", pageParam, this) } 
	 	yelPanel
  }
  
  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(false)
  add(img)
  
  var validate = new StoreQtyValidation(this)
    
  /* The lazy val is initialized on demand when first time they are used.
   * The pageParam variable calls determinePageParam method to set all the 
   * parameters that are needed for ToatalOrderAmount. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method.
   */
  lazy val pageParam = determinePageParam

  def determinePageParam = {
   try{
	  if(Option(rootPageParameters.get("userid").toString()).getOrElse("").size != 0) {
	    /* Initial values assigned to Stock Order */	
	    val sdf = RootApp.dateFormat
	    
	    
	    /* The Order day is set to current date */
	    val paramOrdDay = session.dateFormat format new Date(System.currentTimeMillis())

	    /* Capture the selected puar from the session 
	     * QC 20811
	     * */
    //  val lb1=storeQtyGlue.getCutoffTimes().sorted
	     val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
	     rootPageParameters.set("paramPUAR", (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false =>  rootSession.getEksg() })
	    
	    /* The MerchGrp Nr is null */
	    rootPageParameters.set("paramMerchGrp", "")
	    /* The Assortment is null */
	      rootPageParameters.set("paramOrdDay", paramOrdDay)
	      rootPageParameters.set("paramSL", RootApp.vl)
	      rootPageParameters.set("paramSID", "")
	      rootPageParameters.set("paramCutOff", "")
        rootPageParameters.set("paramArticlelist", "")
        rootPageParameters.set("paramMandArticles", "")
        rootPageParameters.set("paramBlockedArticles", "")
        rootPageParameters.set("paramFlowType", "")
        rootPageParameters.set("paramCommSupp", "")
        rootPageParameters.set("paramPromo", "")
        rootPageParameters.set("paramsSavedFilter", "")
        rootPageParameters.set("paramCOT","")
        rootPageParameters.set("paramECOT","")
        rootPageParameters.set("paramIsOrd","")

	    /*
	     * set the cutoff times for the yellow panel display
	     */
	    val lb=getCutOffTimes(rootPageParameters.get("paramPUAR").toInt,rootPageParameters.get("paramSL").toInt,"-1" )
	    if(lb.size > 0) {
	       rootPageParameters.set("cutOffTime1",lb(0))
	       rootPageParameters.set("cutOffTime2",lb(1))
	     }

	    log.debug("created rootPageParameters: " + rootPageParameters)
	    rootPageParameters	    
	  } else {
	    log.debug("got rootPageParameters: " + rootPageParameters)
	    /* Capture the selected puar and set it to session
	     * QC 20811
	     * */
	     val selPuarStrValue = rootPageParameters.get("paramPUAR")
	     rootSession.capture.put(rootSession.sel_puar, (selPuarStrValue.isNull()) match { case true => rootSession.getEksg(); case false => (selPuarStrValue.toString().toInt)})

	     /* Capture the selected assortment and set it to session 
	      * QC 20811
	      * 
	     val selAssortStrValue = rootPageParameters.get("paramAssortment")
	     val reqAssortment = (selAssortStrValue.isNull() ) match { 
	          case true => ""  
	          case false => selAssortStrValue.toString() }
	     rootSession.capture.put(rootSession.sel_assort,   reqAssortment)*/
	     
	    rootPageParameters
	  } // end of user id check.
   }catch{
     case e:Exception => log.error("Store qty determine page parameters failed",e)
   }
   rootPageParameters
   }// end of determinePageParam 
  /**
   * To get the StockAssignSelectedEntity, with the selected values in the setfilter dialog
   */
  def getSelFilterEntity(): StoreQtySelectedFilterEntity = {
     var entity:  StoreQtySelectedFilterEntity = null
     try{
      val isFromFilter = pageParameters.get("isFromfilter").toString
      log.debug("isFromFilter:"+isFromFilter+" preSelFlEnty:"+preSelFlEnty)
      if (isFromFilter != null && isFromFilter.equals("true")  ) {
          var paramOrdDay: Date= null              
          var paramSID = ""
          var paramCOT=""
          var paramECOT:Boolean=false
          var paramSL = ""
          var paramCutOff = ""
          var storeHierLfd = ""
          var ordCutOffTime = ""
          

          /* main filter criteria */
		  val paramPUAR    = pageParameters.get("paramPUAR").toString()
		  
		  paramSL          = pageParameters.get("paramSL").toString()
		  paramSID         = pageParameters.get("paramSID").toString()
      paramCOT         = pageParameters.get("paramCOT").toString()
      paramECOT        = pageParameters.get("paramECOT").toBoolean() //UFM-146      
      
		  if (pageParameters.get("paramOrdDay").toString().trim().equals(""))paramOrdDay  = null
		  else paramOrdDay      = DateUtil.dateFormat.parse(pageParameters.get("paramOrdDay").toString())
 		  
		  val paramDC    		 = pageParameters.get("paramDC").toString()	

  	      var selectedVals = ArrayBuffer[String]()	  
	      val paramDcList = pageParameters.get("paramDcList").toString()
		  if (paramDcList != null && paramDcList.length() > 0) {
		    selectedVals.clear()
		    paramDcList.split(",").foreach((s:String) => selectedVals.append(s.trim ))
		  } else {
		    selectedVals.clear()
		  }
    	  log.debug("Selected Filter Criteria:")

    	  
         /* Additional filter criteria */
	      val paramSgNr           = pageParameters.get("paramSgNr").toString
	      val paramArtNr          = pageParameters.get("paramArtNr").toString()
	      val paramSubsysNr       = pageParameters.get("paramSubsysNr").toString()
	      val paramArtDesc        = pageParameters.get("paramArtDesc").toString()
	      val paramMerchGrp       = pageParameters.get("paramMerchGrp").toString()
        val paramFlowType       = pageParameters.get("paramFlowType").toString() 
        val paramArticlelist    = pageParameters.get("paramArticlelist").toString() 
        val paramMandArticles    = pageParameters.get("paramMandArticles").toString()
        val paramBlockedArticles = pageParameters.get("paramBlockedArticles").toString()
        val paramCommSupp       = pageParameters.get("paramCommSupp").toString()  
        val paramPromo          = pageParameters.get("paramPromo").toString()  
        val paramsSavedFilter   = pageParameters.get("paramsSavedFilter").toString()  
        val paramIsOrd          =pageParameters.get("paramIsOrd").toBoolean()  
        	tranEnd               = pageParameters.get("tranEnd").toString()
         val paramFutureOrdDay   = pageParameters.get("paramOrdDay").toString() 			
	      /*
	       * get store hier lfd 
	       */     
	     storeMD.foreach(ele =>{
	       
	       if ( paramSID != null && !paramSID.equals("") && ele._2.stNr == paramSID.split("-").head.trim().toInt )  storeHierLfd =ele._2.stHierLfd.toString
	     })// end of foreach
	      
	    log.debug(" storeHierLfd:"+storeHierLfd ) 
 	    /*
	     * set the cutoff times for the yellow panel display
	     */
	    lb=getCutOffTimes(paramPUAR.toInt ,paramSL.toInt, storeHierLfd )
	    if(lb.size > 0) {
	       rootPageParameters.set("cutOffTime1",lb(0))
	       rootPageParameters.set("cutOffTime2",lb(1))
    	   //blnCutOffTime1 = validateCutoffTime(lb(0),paramOrdDay)  //For cutoff time  1
          // blnCutOffTime2 = validateCutoffTime(lb(1),paramOrdDay)  //For cutoff time   2
           //if (blnCutOffTime1 == false ) ordCutOffTime = "1"
           //else if(blnCutOffTime2 ==false ) ordCutOffTime = "2"
	    }   	  
    	  log.debug (" ordCutOffTime:" +ordCutOffTime)
    	  
         /* Create the selected criteria, with selected information */

	      entity =  StoreQtySelectedFilterEntity (paramsSavedFilter
												     ,paramSL
	    		  								 ,paramPUAR
	    		  								 ,paramSID
	    		  								 ,paramSgNr
	    		  								 ,paramArtNr
	    		  								 ,paramSubsysNr
	    		  								 ,paramArtDesc
	    		  								 ,paramDC
	    		  								 ,paramMerchGrp
	    		  								 ,paramOrdDay
	    		  								 ,storeHierLfd
	    		  								 ,ordCutOffTime	    		  								 
												     ,paramFlowType
                             ,paramArticlelist
												     ,paramCommSupp
												     ,paramPromo
                             ,selectedVals
                             ,paramCOT
                             ,paramECOT
							 ,paramFutureOrdDay
							 ,paramMandArticles
 	    		  								 )    
 							  
         /* To set the logged in user id */
         entity.loggedInUserID_=(getLoggedInUserID())
         entity.isOrd_=(paramIsOrd)
        // entity.merGroupId_=(paramMerchGrp)
         entity.blockArtList_=(paramBlockedArticles)
         /*set the multi connection info */
         //val useMultiConn:Boolean = getKeyVal("usemulticonn").toBoolean 
         //val noOfRecordPerConn:Int = getKeyVal("numberofrecordperconn").toInt
         
         //entity.useMultiConn_=(useMultiConn)
         //entity.noOfRecordPerConn_=(noOfRecordPerConn)
         
         filterImg = validate.isAdlFilterCriteriaExists(entity)
         
         /** setting the selected puar and assortment into rootsession */
        rootSession.capture.put(rootSession.sel_puar, paramPUAR.toInt)
       // rootSession.capture.put(rootSession.sel_assort,"")    
      }
     }catch{
       case e:Exception => log.error("Store Qty getSelFilterEntity failed ", e)
     }
      
    return entity
  } // end of getSelFilterEntity
  
  val selFLEnty =  getSelFilterEntity
  
  def getCutOffTimes (puar:Int,sl:Int,storeHierLfd: String ) : ListBuffer[String] = {
       val cutOffTimes = filGlue.getCuttOffTimes(puar,sl,storeHierLfd)
	  cutOffTimes
  } // end of getCutOffTimes 
  /* Create an empty list and then re-assign the list with doInitialize method */
  var masterLbOrds:ListBuffer[StoreQtyArticleEntity] = new ListBuffer[StoreQtyArticleEntity]()
  /** To store the UFO attributes data by grouping all the articles based on SG number */
	var hmSQSGEntities     = HashMap[Int, SQSGSalesInfoEntity]()
  /* Handling  Release status for release buttons */
  var blnRlease1Status = false
  var blnRlease2Status = false
  var blnOrdQty1Exists = false
  var blnOrdQty2Exists = false
  var blnHistoryOrdDate = false 
 if(selFLEnty != null){
   /* To know the data fetching/browing is for history or for current business day */ 
   val dateFormat = DateUtil.dateFormat
    blnHistoryOrdDate = !(DateUtil.isSameDay(selFLEnty.ordDay,DateUtil.getDate (dtFormat.format(DateUtil.getCurrentDate()))) || selFLEnty.ordDay.after(DateUtil.getDate(dtFormat.format(DateUtil.getCurrentDate()))))
	 /* Set cutoff times to selected filter entity */
   	 /*if(lb.size > 0) {
	       selFLEnty.cutOffTime1_=(lb(0))
	       selFLEnty.cutOffTime2_=(lb(1))
	 }*/
   val puarLevelMultiSplitAllowed = RootApp.getSplitAndexcludeToursList(selFLEnty.puar.toInt)
   if(puarLevelMultiSplitAllowed!=null && puarLevelMultiSplitAllowed(0)) 
    {
     storespliteDelDates =storeQtyGlue.getStoreTourSelection(selFLEnty)
     storeMultiSplit =(storespliteDelDates._2==true || storespliteDelDates._3==true || storespliteDelDates._4==true)
    
    }
    selFLEnty.storeMultiSplit = storeMultiSplit
   
     selFLEnty.cutOffTime1_=(selFLEnty.cot)
         //selFLEnty.cutOffTime2_=(selFLEnty.cut)
    
   var hmArtList = new HashMap[ArtVarGeb,StoreQtyArticleEntity]
    try {
      val sqOrdInfoList = storeQtyGlue.getSQOrdEntities(selFLEnty, session.userId())
      hmArtList = sqOrdInfoList._1
      hmSQSGEntities = sqOrdInfoList._2
      setStatus4CotNdRel(hmArtList)
      // To filter only orderble articles based on the isOrderble param
      //      if(selFLEnty.isOrd)hmArtList = hmArtList.filter(mele => mele._2.isArtEligible4Ord1||mele._2.isArtEligible4Ord2)
      /*UFM-454*/
      if (selFLEnty.isExactcot) {
        hmArtList.foreach({ sartEnty =>
          if ((sartEnty._2.cot1 == selFLEnty.cot.substring(0, 5)) && (selFLEnty.isOrd)) {
            hmArtList = hmArtList.filter(mele => mele._2.isArtEligible4Ord1)
          } else if ((sartEnty._2.cot2 == selFLEnty.cot.substring(0, 5)) && (selFLEnty.isOrd)) {
            hmArtList = hmArtList.filter(mele => mele._2.isArtEligible4Ord2)
          }
        })
      } else {
        if (selFLEnty.isOrd) hmArtList = hmArtList.filter(mele => mele._2.isArtEligible4Ord1 || mele._2.isArtEligible4Ord2)
      }
    } catch {
     		case e: Exception => log.error(" Loading article is failed :" ,e)
     		hmArtList = new  HashMap[ArtVarGeb,StoreQtyArticleEntity]
     		showMsg  ("Article Information Not Loaded =>  "+e,  "error")
     }
     	
 	/*
 	 * Sorting the articles by article Number
 	 */
     if (!hmArtList.isEmpty) {
	 		val tempSeq = hmArtList.toSeq.sortBy(r => ( r._2.artNr,r._2.varNr,r._2.gebiNr ))
	 		
	 		tempSeq.foreach(ele => {
	 		  masterLbOrds.append(ele._2)
	 		})
 	 }
  }
  
    /* ufm-616 hide release button based on flag  */
   def releaseButtonEnableMode(puar:Int): Boolean = {
      var flag = storeQtyGlue.getReleaseButtonStatus(puar)
      flag
    }
   
   def ReleaseButtonStatus = if(selFLEnty != null) releaseButtonEnableMode(selFLEnty.puar.toInt) else false
   
   
     /* ufm-671 CFA number  */
   def cfaNumberCheck(puar:Int):Boolean = {
     var flag = storeQtyGlue.getCFACheck(puar)
     flag
   }

  /**
   * Switch webmarkupcontainer's On/Off
   */
  def setVisibilityStatus(): Unit = {
    if (masterLbOrds.size == 0) {
      this.isOrdBlockVisible = false
      img.setVisible(true)
    } else {
      this.isOrdBlockVisible = true
      img.setVisible(false)
    }
  } // end of setVisibilityStatus 	
  
  
  
  
  /* Main WebMarkup Container */	
  val wmcStoreQty = new WebMarkupContainer("mainwmcStQty") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isOrdBlockVisible)
    }
  } // end of artDcBlock wmc def   
  wmcStoreQty.setOutputMarkupId(true)
  wmcStoreQty.setOutputMarkupPlaceholderTag(true)  
  add(wmcStoreQty)
  var storeQtyPanel:StoreQtyPanel = _
  var ArtDetailsPanel:StoreQtyArtDetailsPanel = _

  masterLbOrds = if (isMovieEnable) {
    masterLbOrds.map { mele =>
      {
        if (sqsMap.isDefinedAt(mele.projetId)) { mele.sqsBoxes_=(sqsMap.get(mele.projetId).get._1); mele.sqsDMS_=(sqsMap.get(mele.projetId).get._2 * mele.dms); mele.sqsSB_=(sqsMap.get(mele.projetId).get._3) }
        mele
      }
    }
  } else {
    masterLbOrds.map { mele =>
      {
        if (sqsMap.isDefinedAt(mele.projetId)) { mele.sqsBoxes_=(sqsMap.get(mele.projetId).get._1); mele.sqsDMS_=(sqsMap.get(mele.projetId).get._2 * mele.DMS); mele.sqsSB_=(sqsMap.get(mele.projetId).get._3) }
        mele
      }
    }
  }
 
   storeQtyPanel = new StoreQtyPanel("storeqtypanel",masterLbOrds.toList,selFLEnty,this)
  wmcStoreQty.add(storeQtyPanel)
  
  try {
     ArtDetailsPanel = new StoreQtyArtDetailsPanel("artDetails", this) {
   	/* UFO Attributes panel will be visible only when C02Parameter "CONSIDER_UFO_ATTRIBUTES" value is J */
    override protected def onConfigure() = {
        setVisibilityAllowed(RootApp.isUFOAttributesReq)
      }
    }
  wmcStoreQty.add(ArtDetailsPanel)
  } catch {
    case e: Exception => log.error("Store Qty ArtDetailsPanel loading failed", e)
  }
  /* Set the visibility based on result taken */
  setVisibilityStatus
  /* End of Integration */  
  
    override def onInitialize() {
    log.info("Entering onInitialize()")
    super.onInitialize()  
    log.info("Leaving onInitialize()")
    if(tranEnd !="" || tranEnd !=null){
    log.info(s"${tranEnd} submitparameters: " + pageParameters)
    pageParameters.remove("tranBegin", RootAppConstants.TRANS_BEGIN)
    }
  }

  def showMsg(msg: String,  msgType: String): Unit = {
    msgType match {
      case "info" => info(msg)
      case "error" => error(msg)
      case _ => "Not supported type"
    } //end of match

    add(feedbackPanel)
  } //end of showMsg
 /**
  * To know whether the logged in user capable of read and write operations or only read or no access
  * In no access case we should not give the menu item itself.
  */
  def getSQUserRole() = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN)  || lbUsrRoles.contains(UserRole.CM) || lbUsrRoles.contains(UserRole.STORE) || lbUsrRoles.contains(UserRole.STORE2)  ) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)  || lbUsrRoles.contains(UserRole.SC)  ) {
        usrRole = UserRole.READ
      } else  {
        usrRole = UserRole.NOACCESS
      }
    } catch {
      case e: Throwable => log.error("getSQUserRole operation is failed:" ,e)
    } finally { log.info("getSQUserRole status:" + usrRole) }

    usrRole
  } // end of getStkOrdCorrUserRole 
  /**
   * To respond to the button panel save button action
   */
  def doSave(target: AjaxRequestTarget) {
    doPrintInfo()
log.info(s"${RootAppConstants.TRANS_BEGIN} StoreQty save process started")
    var blnisRefreshRequired = true
    val currentTime = DateUtil.currentLocaleTime()
    val artList4Save: ListBuffer[StoreQtyArticleEntity] = new ListBuffer[StoreQtyArticleEntity]()
    val artListNotSave: ListBuffer[StoreQtyArticleEntity] = new ListBuffer[StoreQtyArticleEntity]()
    val artList4CumValueQty1: ListBuffer[StoreQtyArticleEntity] = new ListBuffer[StoreQtyArticleEntity]()
    val artList4CumValueQty2: ListBuffer[StoreQtyArticleEntity] = new ListBuffer[StoreQtyArticleEntity]()
    DateUtil.isSameDay(selFLEnty.ordDay, DateUtil.getDate(dtFormat.format(DateUtil.getCurrentDate()))) match {
      case true => {
        artList4Save.++=(masterLbOrds.filter(art => ((art.isQty1Modified && art.cot1 >= currentTime && art.isArtEligible4Ord1)
          || (art.isQty2Modified && art.cot2 >= currentTime && art.isArtEligible4Ord2))))
          
        artList4CumValueQty1.++=(masterLbOrds.filter(art => (art.isQty1Modified || (art.ordQty1 > 0f ))))
        
        artList4CumValueQty2.++=(masterLbOrds.filter(art => (art.isQty2Modified || (art.ordQty2 > 0f))))     

        artListNotSave.++=(masterLbOrds.filter(art => (art.isQty1Modified && (art.cot1 <= currentTime || !art.isArtEligible4Ord1)
          || (art.isQty2Modified && (art.cot2 <= currentTime || !art.isArtEligible4Ord2)))))

      }
      case false => {
        artList4Save.++=(masterLbOrds.filter(_.isQty1Modified) ++ masterLbOrds.filter(_.isQty2Modified))
        artList4CumValueQty1.++=(masterLbOrds.filter(art => (art.isQty1Modified || (art.ordQty1 > 0f ))))       
        artList4CumValueQty2.++=(masterLbOrds.filter(art => (art.isQty2Modified || (art.ordQty2 > 0f))))
       // artListNotSave.++=(masterLbOrds.filter(_.isQty2Modified))
      }
    }
   /* artList4Save.++=(masterLbOrds.filter(art => ((art.isQty1Modified && art.cot1 >= currentTime && art.isArtEligible4Ord1)
      || (art.isQty2Modified && art.cot2 >= currentTime && art.isArtEligible4Ord2))))

    artListNotSave.++=(masterLbOrds.filter(art => (art.isQty1Modified && (art.cot1 <= currentTime || !art.isArtEligible4Ord1)

      || (art.isQty2Modified && (art.cot2 <= currentTime || !art.isArtEligible4Ord2)))))*/

    try {
        
   /* 18.2.000 Article Blocking in Store Quantity screen  */
      val blockOperationList = masterLbOrds.filter(_.isBlockArtChanged)
      if(blockOperationList.size > 0 )storeQtyGlue.doSaveCheckdArtList(blockOperationList, selFLEnty)
      storeQtyPanel.cumValueDisplay(artList4CumValueQty1, artList4CumValueQty2)      
      if (artList4Save.size > 0) {
        val result = storeQtyGlue.doSync(artList4Save, selFLEnty)
        blnFilterSubmit = true
        log.debug("Store Qty doSave() result:" + result)
        result match {
          case 0 => {
            log.info("Orders saved/updated successfully ")
            showInfoMsg(getKeyVal("storeQtySaveSuccess"), target)
          }
          case -1 => showErrorMsg("Save is aborted", target)
          case _  => log.info("no changes to Orders for saved/update ")
        } // end of match
        val resultMap = HashMap(masterLbOrds map { ele => (ele.avg, (ele.buyingBdlQty, ele.isPromotionActive, ele.klbm, ele.vkSellPrice, ele.vkSellPriceDD1, ele.vkSellPriceDD2, ele.taxClass, ele.hklBez, ele.va, ele.isSplitAllowed, ele.maxSplitAtArtLevel, ele.storeStock, ele.openDelQtyCurrMonth, ele.openDelQtyNextMonth)) }: _*)
        doRefresh(target, resultMap)
      }
      
     if(blockOperationList.size > 0 && artList4Save.size ==0 ){
        showInfoMsg(getKeyVal("storeQtySaveSuccess"), target)
        val resultMap = HashMap(masterLbOrds map { ele => (ele.avg, (ele.buyingBdlQty, ele.isPromotionActive, ele.klbm, ele.vkSellPrice, ele.vkSellPriceDD1, ele.vkSellPriceDD2, ele.taxClass, ele.hklBez, ele.va, ele.isSplitAllowed, ele.maxSplitAtArtLevel, ele.storeStock, ele.openDelQtyCurrMonth, ele.openDelQtyNextMonth)) }: _*)
        doRefresh(target, resultMap)
      }

      if (artList4Save.size > 0 && artListNotSave.size > 0) {val mesg = getKeyValue("cot1_expired_save_message", HashMap().+=("artList" -> artListNotSave.map(_.artNr).mkString(","), "servertime" -> DateUtil.currentLocaleTime()))
        showInfoMsg(mesg, target)
        log.info("Store Qty  values not saved: "+ mesg)
        }
      else if (artListNotSave.size > 0) {val mesg = getKeyValue("cot1_expired_save_message", HashMap().+=("artList" -> artListNotSave.map(_.artNr).mkString(","), "servertime" -> DateUtil.currentLocaleTime()))
        showErrorMsg(mesg, target)
      log.info("Store Qty  values not saved: "+ mesg)
      }

    } catch {
      case e: Exception => {
        blnisRefreshRequired = false
        log.error(" doSave() save failed ", e)
        showErrorMsg("Save Operation Aborted " + e, target)

      }
    }
     log.info(s"${RootAppConstants.TRANS_END} StoreQty save process ended")
  } // end of doSave 
  /**
   * To respond to the button panel release1 button action
   */
  def doRelease1(target: AjaxRequestTarget) {
   log.info(s"${RootAppConstants.TRANS_BEGIN} USER [ " + selFLEnty.loggedInUserID + " ]  STORE  [" + selFLEnty.sid + "]  Start: doRelease1() "); val startTime = DateUtil.getLogTime
    doPrintInfo()
    var blnisRefreshRequired = true
   var dsdTypeList: ListBuffer[StoreQtyArticleEntity] = new ListBuffer[StoreQtyArticleEntity]()
    val currentTime = DateUtil.currentLocaleTime()
    val artListNotSave: ListBuffer[StoreQtyArticleEntity] = new ListBuffer[StoreQtyArticleEntity]()
    masterLbOrds.filter(art => art.changeType == StateChangeType.ADD || art.changeType == StateChangeType.UPDATE).groupBy(_.projetId).foreach(ele => {
      if (ele._2.head.cot1 < currentTime) artListNotSave.++=(ele._2)
    })
    val artList4Save = masterLbOrds.filter(ele => ((ele.ordQty1 > 0 || ele.multiordQty2 >0 || ele.multiordQty3 >0 || ele.multiordQty4 >0) && currentTime < ele.cot1 && !ele.isRelease1Done))
    val proIdList = if (artList4Save.size > 0) artList4Save.groupBy(_.projetId).keySet.toList else List()
    artList4Save.++=:(masterLbOrds.filter(ele => ((ele.ordQty2 > 0 || ele.multiordQty22 >0 || ele.multiordQty23 >0 || ele.multiordQty24 >0) && ele.isQty2Modified)))
   
    if (proIdList.size > 0) {
      try {
        /* Call doSync before release */
        val res = storeQtyGlue.doSync(artList4Save, selFLEnty)
        btnPanel.setSaveBtnStatus(false, target)
        val result = storeQtyIUGlue.doRelease(selFLEnty, 1, proIdList)
        result match {
          case "Export is  triggered successfully" =>
            {
              log.info(" Export is  triggered successfully ")
              try {
                dsdTypeList = artList4Save.filter { ele => ele.flowType == RootAppConstants.DSD_TYP }
                if (dsdTypeList.nonEmpty) {
                  var ordNums = new StringBuffer()
                  val OrdNumMap = dsdTypeList.groupBy(ele => (ele.ordNo1))
                  OrdNumMap.foreach(ele => {
                    ordNums.append(ele._1)
                    ordNums.append(",")
                  })
                  ordNums = ordNums.deleteCharAt(ordNums.length() - 1)
                  //                   storeQtyIUGlue.setRunStatus4DSD(ordNums.toString(), RootAppConstants.DSD_ORD_RUN)
                  var ordList = ordNums.toString.split(",") //UFM-483 
                  ordList.foreach { ord =>
                    val status = storeQtyIUGlue.getOrdStat4DSD(ord)
                    if (status != "EXP") {
                      storeQtyIUGlue.setRunStatus4DSD(ord.toString(), RootAppConstants.DSD_ORD_RUN)
                    }
                  }
                  
                  val dsdTypeMap = dsdTypeList.groupBy(ele => (ele.projetId, ele.delDay1)).filter(mele => expStatus(mele._1._1, mele._1._2))
                  dsdTypeMap.foreach(ele => {
                    exportDSDArticles(ele._1._1, ele._1._2, selFLEnty.puar.toInt, selFLEnty.storeHierLfd.toInt, 1).onComplete {
                      case Success(str) => { log.info("Export is executed successfully: " + str + " ( USER [ " + selFLEnty.loggedInUserID + " ]  STORE  [" + selFLEnty.sid + "] cutOffTimeNumber [" + " " + "] Total  " + DateUtil.getLogDuration(startTime) + " )") }
                      case Failure(ex)  => { log.info("Export  execution is failed: " + ex) }
                    }
                    //getAutoExport().doDSDExportFromSQScreen(ele._1._1, ele._1._2,selFLEnty.puar.toInt,selFLEnty.storeHierLfd.toInt, 1)
                  })
                }
              } catch {
                case e: Exception => log.error("DSD AutoExport failed ", e)
              }
            }
          case _ => showErrorMsg("Release1 Operation Aborted ", target)
        }
      } catch {
        case e: Exception => {
          blnisRefreshRequired = false
          log.error(" doRelease1()  failed ", e)
          showInfoMsg("Release1 Operation Aborted " + e, target)
        }
      }
      val resultMap = HashMap(masterLbOrds map { ele => (ele.avg, (ele.buyingBdlQty, ele.isPromotionActive, ele.klbm, ele.vkSellPrice, ele.vkSellPriceDD1, ele.vkSellPriceDD2, ele.taxClass, ele.hklBez, ele.va, ele.isSplitAllowed, ele.maxSplitAtArtLevel, ele.storeStock, ele.openDelQtyCurrMonth, ele.openDelQtyNextMonth)) }: _*)
      log.info(" USER [ " + selFLEnty.loggedInUserID + " ]  STORE  [" + selFLEnty.sid + "] End: doRelease1(): doRelease1() method duration " + DateUtil.getLogDuration(startTime))

      if (blnisRefreshRequired) doRefresh(target, resultMap)

    } else {
      val resultMap = HashMap(masterLbOrds map { ele => (ele.avg, (ele.buyingBdlQty, ele.isPromotionActive, ele.klbm, ele.vkSellPrice, ele.vkSellPriceDD1, ele.vkSellPriceDD2, ele.taxClass, ele.hklBez, ele.va, ele.isSplitAllowed, ele.maxSplitAtArtLevel, ele.storeStock, ele.openDelQtyCurrMonth, ele.openDelQtyNextMonth)) }: _*)
      doRefresh(target, resultMap)

    }
    if (artListNotSave.size > 0) {val mesg = getKeyValue("cot1_expired_save_message", HashMap().+=("artList" -> artListNotSave.map(_.artNr).mkString(","), "servertime" -> DateUtil.currentLocaleTime()))
      showErrorMsg(mesg, target)
      log.error("Store Qty  release failed: "+""+mesg)}
    log.info(s"${RootAppConstants.TRANS_END} StoreQty Rel1 process ended")
  }// end of doRelease  
  
  /*UFM-483*/
  def expStatus(proId:Long, delDate:Date) : Boolean = {
    val status = storeQtyIUGlue.getOrdStatus4DSD(proId,delDate)
    status
  }
  
  /// export for DSD articles 
  private def exportDSDArticles(proID:Long,delDate:Date,puar:Int, strNum:Int,cutoff:Int) = future {
   try{
        log.info("AutoExport for DSD From Store Screen Job triggred at " + DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)) + "for project"+
            proID+"del date "+delDate+"for Store"+strNum)
      getAutoExpDSD.doExportDSDProject(proID,delDate,puar,strNum,cutoff:Int)
   }
   catch {
      case e: Exception => log.error("DSD AUTOEXPORTFROMSQ is Failed  ", e)
    }
  }
  def getAutoExpDSD(): AutoExportDSD = {
    if (autoExpDSD == null) autoExpDSD = new AutoExportDSD()
    autoExpDSD
  }
  
  /**
   * To respond to the button panel release2 button action
   */
  /* def doRelease2(target: AjaxRequestTarget) {
    log.info(" USER [ "+ selFLEnty.loggedInUserID +" ]  STORE  ["+ selFLEnty.sid +"] Start: doRelease2() "); val startTime = DateUtil.getLogTime
    doPrintInfo()
    var blnisRefreshRequired = true     
     var isModified= false
      lb=getCutOffTimes(rootPageParameters.get("paramPUAR").toInt,rootPageParameters.get("paramSL").toInt,selFLEnty.storeHierLfd )
	    
	   	 if(lb.size > 0) {
	   	   
		       if(selFLEnty.cutOffTime2.trim().compareTo(lb(1).trim())>0 )
		      isModified =true
		 }
    var paramOrdDay:Date =null
   if (pageParameters.get("paramOrdDay").toString().trim().equals(""))paramOrdDay  = null
      else paramOrdDay      = DateUtil.dateFormat.parse(pageParameters.get("paramOrdDay").toString())
      
      if(!validateCutoffTime(lb(1),paramOrdDay)){
//    if(isSaveAllowed){
     try{
		/* Call doSync before release */
		val res = storeQtyGlue.doSync(masterLbOrds,selFLEnty)
		btnPanel.setSaveBtnStatus(false, target)
		val result  = storeQtyIUGlue.doRelease(selFLEnty,2,proIdList)
		result match {
          case  "Export is  triggered successfully"   => log.info(" Export is  triggered successfully ")
          case  "COT2 status updated successfully"   => log.info(" COT2 status updated successfully ")
          case _ => showErrorMsg("Release2 Operation Aborted ", target)
        }		
      }catch {			
       case e:Exception => {
		   blnisRefreshRequired = false
		   log.error(" doRelease2()  failed " ,e)
		   showErrorMsg("Release2 Operation Aborted "+e, target)
       	}	
      }    
      val resultMap = HashMap(masterLbOrds map {ele => (ele.avg, (ele.buyingBdlQty,ele.isPromotionActive,ele.klbm,ele.vkSellPrice, ele.vkSellPriceDD1 ,ele.vkSellPriceDD2 ,ele.taxClass,ele.hklBez,ele.va,ele.isSplitAllowed,ele.maxSplitAtArtLevel,ele.storeStock,ele.openDelQtyCurrMonth,ele.openDelQtyNextMonth))} : _*)
      log.info(" USER [ "+ selFLEnty.loggedInUserID +" ]  STORE  ["+ selFLEnty.sid +"] End: doRelease2(): doRelease2() method duration " + DateUtil.getLogDuration(startTime))
  	  if (blnisRefreshRequired)  doRefresh(target, resultMap)
  	  
    }else{
         val resultMap = HashMap(masterLbOrds map {ele => (ele.avg, (ele.buyingBdlQty,ele.isPromotionActive,ele.klbm,ele.vkSellPrice, ele.vkSellPriceDD1 ,ele.vkSellPriceDD2 ,ele.taxClass,ele.hklBez,ele.va,ele.isSplitAllowed,ele.maxSplitAtArtLevel,ele.storeStock,ele.openDelQtyCurrMonth,ele.openDelQtyNextMonth))} : _*)
        doRefresh(target,resultMap)
          if(isModified)
         showErrorMsg(getKeyVal("cot2_modify_message")+ DateUtil.getLogTime, target)
         else showErrorMsg(getKeyVal("cot2_expired_message")+ DateUtil.getLogTime, target)
      }
  }// end of doRelease 
  */

/*def doRelease2(target: AjaxRequestTarget) {
    log.info(" USER [ "+ selFLEnty.loggedInUserID +" ]  STORE  ["+ selFLEnty.sid +"] Start: doRelease2() "); val startTime = DateUtil.getLogTime
    doPrintInfo()
    var blnisRefreshRequired = true     
     var isModified= false
      lb=getCutOffTimes(rootPageParameters.get("paramPUAR").toInt,rootPageParameters.get("paramSL").toInt,selFLEnty.storeHierLfd )
      
       if(lb.size > 0) {
         
           if(selFLEnty.cutOffTime2.trim().compareTo(lb(1).trim())>0 )
          isModified =true
     }
    var paramOrdDay:Date =null
   if (pageParameters.get("paramOrdDay").toString().trim().equals(""))paramOrdDay  = null
      else paramOrdDay      = DateUtil.dateFormat.parse(pageParameters.get("paramOrdDay").toString())
      
    
      val currentTime = DateUtil.currentLocaleTime().replace(":","").toInt
        val artListByProId = masterLbOrds.filter(ele=> (ele.ordQty1>0 && currentTime > ele.cot1.replace(":","").toInt && ele.isRelease1Done)).groupBy(_.projetId)
        val proIdList = artListByProId.keySet.toList
      if(proIdList.size>0){
      //if(!validateCutoffTime(lb(1),paramOrdDay)){
//    if(isSaveAllowed){
     try{
     Call doSync before release 
    val res = storeQtyGlue.doSync(masterLbOrds,selFLEnty)
    btnPanel.setSaveBtnStatus(false, target)
    val result  = storeQtyIUGlue.doRelease(selFLEnty,1,proIdList)
    result match {
          case  "Export is  triggered successfully"   => log.info(" Export is  triggered successfully ")
          case  "COT2 status updated successfully"   => log.info(" COT2 status updated successfully ")
          case _ => showErrorMsg("Release2 Operation Aborted ", target)
        }   
      }catch {      
       case e:Exception => {
       blnisRefreshRequired = false
       log.error(" doRelease2()  failed " ,e)
       showErrorMsg("Release2 Operation Aborted "+e, target)
        } 
      }    
      val resultMap = HashMap(masterLbOrds map {ele => (ele.avg, (ele.buyingBdlQty,ele.isPromotionActive,ele.klbm,ele.vkSellPrice, ele.vkSellPriceDD1 ,ele.vkSellPriceDD2 ,ele.taxClass,ele.hklBez,ele.va,ele.isSplitAllowed,ele.maxSplitAtArtLevel,ele.storeStock,ele.openDelQtyCurrMonth,ele.openDelQtyNextMonth))} : _*)
      log.info(" USER [ "+ selFLEnty.loggedInUserID +" ]  STORE  ["+ selFLEnty.sid +"] End: doRelease2(): doRelease2() method duration " + DateUtil.getLogDuration(startTime))
      if (blnisRefreshRequired)  doRefresh(target, resultMap)
      
    }else{
         val resultMap = HashMap(masterLbOrds map {ele => (ele.avg, (ele.buyingBdlQty,ele.isPromotionActive,ele.klbm,ele.vkSellPrice, ele.vkSellPriceDD1 ,ele.vkSellPriceDD2 ,ele.taxClass,ele.hklBez,ele.va,ele.isSplitAllowed,ele.maxSplitAtArtLevel,ele.storeStock,ele.openDelQtyCurrMonth,ele.openDelQtyNextMonth))} : _*)
        doRefresh(target,resultMap)
          if(isModified)
         showErrorMsg(getKeyVal("cot2_modify_message")+ DateUtil.getLogTime, target)
         else showErrorMsg(getKeyVal("cot2_expired_message")+ DateUtil.getLogTime, target)
      }
  }*/// end of doRelease
  /**
   * Respond on button panel refresh button
   * To refresh/sync the data with DB, unsaved changes are lost
   */
  def doRefresh(target: AjaxRequestTarget, hmPrices:HashMap[ArtVarGeb,(Float,Boolean,Float,Float,Float,Float,String,String,String,Boolean,Int,Float,Float,Float)]=null,isFromRefreshBtn:Boolean = false) {
		log.debug("Store Qty doRefresh called....")
		masterLbOrds.clear()
		doInitailize(hmPrices,true)

    masterLbOrds = if (isMovieEnable) {
      masterLbOrds.map { mele =>
        {
          if (sqsMap.isDefinedAt(mele.projetId)) { mele.sqsBoxes_=(sqsMap.get(mele.projetId).get._1); mele.sqsDMS_=(sqsMap.get(mele.projetId).get._2 * mele.dms); mele.sqsSB_=(sqsMap.get(mele.projetId).get._3) }
          mele
        }
      }
    } else {
      masterLbOrds.map { mele =>
        {
          if (sqsMap.isDefinedAt(mele.projetId)) { mele.sqsBoxes_=(sqsMap.get(mele.projetId).get._1); mele.sqsDMS_=(sqsMap.get(mele.projetId).get._2 * mele.DMS); mele.sqsSB_=(sqsMap.get(mele.projetId).get._3) }
          mele
        }
      }
    }
		storeQtyPanel.doRefresh(target, masterLbOrds.toList,isFromRefreshBtn)
		/* To set the save button status */
        btnPanel.setSaveBtnStatus(false, target)
        //setCutOffTimesInYellowPanel
         btnPanel.setRelease1BtnStatus((blnOrdQty1Exists &&  DateUtil.isSameDay(selFLEnty.ordDay,DateUtil.getDate (dtFormat.format(DateUtil.getCurrentDate()))))&& ReleaseButtonStatus, target)
        //btnPanel.setRelease2BtnStatus(blnOrdQty2Exists && !blnRlease2Status && !blnHistoryOrdDate && !blnCutOffTime2 && (blnCutOffTime1 || blnRlease1Status), target)
        /* Reload the Store Qty screen */
        // setResponsePage(classOf[StoreQtyScreen], pageParameters)
        //setReleaseTimes
target.add(yellowPanel.wmc)
target.add(feedbackPanel)
  }// end of doRefresh
  def doPrintInfo(){
      masterLbOrds.foreach(ele => {
        log.debug("ArticleNR: "+ele.artNr+ " Var:"+ele.varNr+" GebiMr:"+ele.gebiNr+" /tStateChange:"+ele.getChangeType) 
    })
  }// end of doPrintInfo
   /**
   * generates a CSV Report 
   * 
   */
	def doReport() {	
			log.debug("Store Qty doReport called....")   
     log.info(s"${RootAppConstants.TRANS_BEGIN} StoreQty report generation process started")
            getRequestCycle().scheduleRequestHandlerAfterCurrent(new IRequestHandler() {
	                                                                      
		      override def detach( requestCycle : IRequestCycle) {}
		
		      override def respond(requestCycle : IRequestCycle) {
				try {
			          val httpResponse = requestCycle.getResponse().getContainerResponse().asInstanceOf[HttpServletResponse]
			          httpResponse.setContentType("text/csv; charset=UTF-8")
			          httpResponse.setCharacterEncoding("UTF-8")
			          httpResponse.setHeader("Content-disposition", "attachment; filename=" + "StoreQuantities.csv" )
			          val bom = Array(239.toByte, 187.toByte, 191.toByte)
			          val res =   httpResponse.getOutputStream()
			          res.write(bom)
			          res.write(createExportData.toString().getBytes("UTF-8"))
			    } catch { 
			    	case e: IllegalStateException => log.error("Error in Report" ,e)
			    	case ex:Exception => log.error("Error in Report" ,ex)
			        case _:Throwable => log.error("")
			    }
			  }
	      });
    log.info(s"${RootAppConstants.TRANS_END} StoreQty report generation process ended")
	}// end of doReport
	 /**
   * Prepares the data for exporting the report to csv file
   */
   def createExportData ( ) : StringBuffer = {
     
     /*This parameter STORE_REPORT_SUPPRESS_ZERO_ORDERS
      * from the c02_Parameters decides whether we must show the zero orders or not.
      * 
      * columns : Order Quantity and Quant. in BB
      * 
      * 0 = articles with order qty =0 are printed with 0,00 in for quantity fields
	  * 1 = articles with order qty =0 are not printed at all in the report
      *	2  articles with order qty =0 are printed but quantity is shown as blank
      *
      **/
     val zeroOrder = RootApp.zeroOrders 
    	/* Code for future enhancement , if needed to support the locale. */
		// liExport.append(quotes+ele._varDesc.replace("\"","")+quotes)   
		// val nf = NumberFormat.getInstance(rootSession.getLocale()));
		// nf.setGroupingUsed(true);
     /* Always show the numbers in German format */
     val numFormater = NumberFormat.getInstance(Locale.GERMAN)
		    /* Fetches the current list to display */
			val data1 = masterLbOrds
			val liExport = new ListBuffer[Any]()
			val quotes = """""""
			liExport.clear()
			var sb = new StringBuffer()
            sb.append ("\n")
            sb.append (getKeyVal("releaseSta1")+";"+selFLEnty.releaseTime1+";"+";")
            sb.append (getKeyVal("releaseSta2")+";"+selFLEnty.releaseTime2)				
			sb.append ("\n")	
			sb.append ("\n")
			val lblSortGrp = getKeyVal ("sortgroupLnk")
			val lblMerchGrp = getKeyVal ("merchandizegroupLnk")
			val lblSubsysNr = getKeyVal ("subsysNumberLnk")
			val lblArtNo = getKeyVal ("artnoLnk")
			val lblVarNo = getKeyVal ("varnoLnk")
			val lblTaxClass = getKeyVal ("taxClassLnk")
			val lblSalesBdl = getKeyVal ("salesbundleLnk")
			val lblBuyingBdl = getKeyVal ("buyingbundleLnk")
			val lblBuyingBdlQty = getKeyVal ("buyingbundleQtyLnk")
			
			val lblVa = getKeyVal ("vaLnk")
			val lblArtDesc = getKeyVal ("articleDescriptionLnk")
			val lblVarDesc = getKeyVal ("variantDescriptionLnk")
			val lblComments = getKeyVal ("commentsLnk")
			val lblDCMoq = getKeyVal ("dcMoqLnk")
			val lblFactor = getKeyVal ("dcMoqFactorLnk")
			val lblKlbm = getKeyVal ("klbmLnk")
			
			val lblDcNr = getKeyVal ("dcNrLnk")
			val lblDcName = getKeyVal ("dcNameLnk")
			val lblOrderQty1 = getKeyVal ("orderQty1Lnk")
			val lblOrderQty12 = getKeyVal ("orderQty12Lnk")
			val lblOrderQty13 = getKeyVal ("orderQty13Lnk")
			val lblOrderQty14 = getKeyVal ("orderQty14Lnk")
			val lblDelDay1 = getKeyVal ("delDay1Lnk")
			val lblSplit1 = getKeyVal ("split1Lnk")
			val lblOrderQty2 = getKeyVal ("orderQty2Lnk")
			val lblOrderQty22 = getKeyVal ("orderQty22Lnk")
			val lblOrderQty23 = getKeyVal ("orderQty23Lnk")
			val lblOrderQty24 = getKeyVal ("orderQty24Lnk")
			val lblDelDay2 = getKeyVal ("delDay2Lnk")
			val lblSplit2 = getKeyVal ("split2Lnk")
			
			val lblOpenDel = getKeyVal ("openDeliveryLnk")
			val lblOpenDelDate = getKeyVal ("openDelDateLnk")
			val lblSPToday = getKeyVal ("salespricetodayLnk")
			val lblSPDD1 = getKeyVal ("salespriceDD1Lnk")
			val lblSPDD2 = getKeyVal ("salespriceDD2Lnk")
			val lblMargin = getKeyVal ("marginLnk")
			
			val lblReke = getKeyVal ("buyingpriceLnk")
			val lblToday = getKeyVal ("todayLnk")
			val lblFuture = getKeyVal ("futureLnk")
			val lblStoreStock = getKeyVal ("storeStockLnk")
			
			
      /**
       * 1EGT211104_New_Sorting_of_UFM_Storescreen_and_OPL changes implemented
       */
      sb.append (lblSortGrp+";"+lblSubsysNr+";"+lblMerchGrp+";")
      sb.append (lblArtNo+";"+lblVarNo+";"+lblArtDesc+";"+lblVarDesc+";")
      sb.append (lblDCMoq+";"+lblFactor+";"+lblKlbm+";"+lblOrderQty1+";"++lblOrderQty12+";"++lblOrderQty13+";"++lblOrderQty14+";"+lblDelDay1+";"+lblOrderQty2+";"+lblOrderQty22+";"+lblOrderQty23+";"+lblOrderQty24+";"+lblDelDay2+";")
      sb.append (lblStoreStock+";"+lblToday+";"+lblFuture+";")
      sb.append (lblSPToday+";"+lblSPDD1+";"+lblSPDD2+";")
      sb.append (lblTaxClass+";"+lblSalesBdl+";"+lblBuyingBdl+";"+lblBuyingBdlQty +";")
      sb.append (lblVa+";"+lblDcNr+";"+lblDcName+";")
      sb.append (lblOpenDel+";"+lblOpenDelDate)
			    
			sb.append("\n")
		    
			data1.foreach(ele =>  {
		     liExport.append(quotes+ele.sortGrpNr+quotes)
		     liExport.append(quotes+ele.subSysNr+quotes)
		     liExport.append(quotes+ele.merchGrp+quotes)
		     
		     liExport.append(quotes+ele.artNr+quotes)
		     liExport.append(quotes+ele.varNr+quotes)
		     liExport.append(quotes+ele.artDesc+quotes)
		     liExport.append(quotes+ele.varDesc+quotes)
		     
		     liExport.append(quotes+numFormater.format(ele.dcmoq)+quotes)
		     if (ele.dcFactor) {
		       liExport.append(quotes+"Yes"+quotes)
		     } else {
		    	 liExport.append(quotes+"No"+quotes)
		     }
		     liExport.append(quotes+numFormater.format(ele.klbm)+quotes)
		     
		     /* if n_value = 2, then the zero orders are visible with null */
		     if (zeroOrder == "2") { 
		       if(ele.ordQty1 == 0.0){
		         liExport.append(quotes+" "+quotes)
		       }
		       else liExport.append(quotes+numFormater.format(ele.ordQty1)+quotes)
		       if(ele.multiordQty2 == 0.0){
		         liExport.append(quotes+" "+quotes)
		       }
		       else liExport.append(quotes+numFormater.format(ele.multiordQty2)+quotes)
		       if(ele.multiordQty3 == 0.0){
		         liExport.append(quotes+" "+quotes)
		       }
		       else liExport.append(quotes+numFormater.format(ele.multiordQty3)+quotes)
		       if(ele.multiordQty4 == 0.0){
		         liExport.append(quotes+" "+quotes)
		       }
		       else liExport.append(quotes+numFormater.format(ele.multiordQty4)+quotes)
		     }
		     else {
		       liExport.append(quotes+numFormater.format(ele.ordQty1)+quotes)
		       liExport.append(quotes+numFormater.format(ele.multiordQty2)+quotes)
		       liExport.append(quotes+numFormater.format(ele.multiordQty3)+quotes)
		       liExport.append(quotes+numFormater.format(ele.multiordQty4)+quotes)
		     }
		     var dd1 = ""
		     if (ele.delDay1 != null) dd1 = DateUtil.dateFormat.format(ele.delDay1)
		     liExport.append(quotes+dd1+quotes)
		     
		     /* if n_value = 2, then the zero orders are visible with null */
		     if (zeroOrder == "2") { 
		       if(ele.ordQty2 == 0.0){
		         liExport.append(quotes+" "+quotes)
		       }
		       else liExport.append(quotes+numFormater.format(ele.ordQty2)+quotes)
		       if(ele.multiordQty22 == 0.0){
		         liExport.append(quotes+" "+quotes)
		       }
		       else liExport.append(quotes+numFormater.format(ele.multiordQty22)+quotes)
		       if(ele.multiordQty23 == 0.0){
		         liExport.append(quotes+" "+quotes)
		       }
		       else liExport.append(quotes+numFormater.format(ele.multiordQty23)+quotes)
		       if(ele.multiordQty24 == 0.0){
		         liExport.append(quotes+" "+quotes)
		       }
		       else liExport.append(quotes+numFormater.format(ele.multiordQty24)+quotes)
		     } else {
		       liExport.append(quotes+numFormater.format(ele.ordQty2)+quotes)
		       liExport.append(quotes+numFormater.format(ele.multiordQty22)+quotes)
		       liExport.append(quotes+numFormater.format(ele.multiordQty23)+quotes)
		       liExport.append(quotes+numFormater.format(ele.multiordQty24)+quotes)
		     }
		     var dd2 = ""
		     if (ele.delDay2 != null) dd2 = DateUtil.dateFormat.format(ele.delDay2)
		     liExport.append(quotes+dd2+quotes)
		     
         liExport.append(quotes+numFormater.format(ele.storeStock)+quotes)  
         liExport.append(quotes+numFormater.format(ele.todayQty)+quotes)
         liExport.append(quotes+numFormater.format(ele.futureQty)+quotes)
		     
		     liExport.append(quotes+numFormater.format(ele.vkSellPrice)+quotes)
		     liExport.append(quotes+numFormater.format(ele.vkSellPriceDD1)+quotes)
		     liExport.append(quotes+numFormater.format(ele.vkSellPriceDD2)+quotes)
		     
         
		     liExport.append(quotes+ele.taxClass+quotes)
		     liExport.append(quotes+ele.salesBdl+quotes)
         liExport.append(quotes+ele.gebiNr+quotes)
         liExport.append(quotes+numFormater.format(ele.buyingBdlQty)+quotes)
         liExport.append(quotes+ele.va+quotes)
          
		     liExport.append(quotes+ele.dcNr+quotes)
         liExport.append(quotes+ele.dcName+quotes)
		     liExport.append(quotes+numFormater.format(ele.openDelQtyCurrMonth)+quotes)
         liExport.append(quotes+numFormater.format(ele.openDelQtyNextMonth)+quotes)
		    
		     
		     /* QC : 17784 :  Added getOrElse, to remove the Some and None text in return 
		     liExport.append(quotes+ele.comments.getOrElse("")+quotes)
		     liExport.append(quotes+ele.maxSplitAtArtLevel+quotes) //-- split 1
		     liExport.append(quotes+ele.maxSplitAtArtLevel+quotes) //-- split 2		     
		     liExport.append(quotes+numFormater.format(ele.margin)+quotes)
		     liExport.append(quotes+numFormater.format(ele.ekBuyPriceToday)+quotes) */
		    
		     
		     /* If the n_value = 1 for the parameter: STORE_REPORT_SUPPRESS_ZERO_ORDERS , then the articles with zero orders are not added to the report*/ 
			 if (!(zeroOrder == "1" && (ele.ordQty1 == 0.0 && ele.ordQty2 == 0.0)))  {
			    sb.append(liExport.mkString(";"))
			    sb.append("\n")
			 }
			    log.debug ("Report values " + sb.toString())
			    liExport.clear()
				    
			})
           sb
   } // End of createReportData
	
   /**
  * Compare the First/Second CutOff times with The ordering time to decide whether the 
  * Quantity1/Quantiy2 entry fields to enable/disable 
  */
 
   /*def validateCutoffTime(cutofftime: String, ordday: Date) :Boolean =  {
     var blnResult = false
     var  cdl = -1
		  
          val dateFormat = DateUtil.dateFormat
          val timeFormat = new SimpleDateFormat("HH:mm")
          val dateTimewithSesFormat = new SimpleDateFormat("dd.MM.yyyy HH:mm:ss")
     	  
     	  
     	  if( DateUtil.isSameDay(ordday,DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))) ) { 
     		   
     			if ( (cutofftime != null ) && (!cutofftime.equals("") ) )  { 
     				cdl = cutofftime.replace(":","").toInt 
     				val currTime =  (DateUtil.getLocalDateTime(dateTimewithSesFormat.format(new Date()), timeFormat).replace(":","")).toInt
     				log.debug(" currTime:"+currTime+" cutofftime:"+cdl)
     				if(   currTime > cdl ) {
     						blnResult= true
     				}
     			}
     	  }else{blnResult=true} 
          blnResult
    }// end of validateCutoffTime
   
   




   *//**
  * Compare the First/Second CutOff times with The ordering time to decide whether the 
  * Quantity1/Quantiy2 entry fields to enable/disable 
  *//*
  def validateCutoffTime_new(cutofftime: String) :Boolean =  {
     var blnResult = false
     var  cdl = -1
      
          val dateFormat = DateUtil.dateFormat
          val timeFormat = new SimpleDateFormat("HH:mm")
          val dateTimewithSesFormat = new SimpleDateFormat("dd.MM.yyyy HH:mm:ss")
        
        
        if( DateUtil.isSameDay(selFLEnty.ordDay,DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))) ) { 
           
          if ( (cutofftime != null ) && (!cutofftime.equals("") ) )  { 
            cdl = cutofftime.replace(":","").toInt 
            val currTime =  (DateUtil.getLocalDateTime(dateTimewithSesFormat.format(new Date()), timeFormat).replace(":","")).toInt
            log.debug(" currTime:"+currTime+" cutofftime:"+cdl)
            if(   currTime > cdl ) {
                blnResult= true
            }
          }
        }else{blnResult=true} 
          blnResult
    }// end of validateCutoffTime
*//*  
  def validateCutoffTime2(cutofftime1: String,cutofftime2: String, ordday: Date) :Boolean =  {
     var blnResult = false
     var  cdl1 = -1
     var  cdl2 = -1
		  
          val dateFormat = DateUtil.dateFormat
          val timeFormat = new SimpleDateFormat("HH:mm")
     	  
     	  if( DateUtil.isSameDay(ordday,DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))) ) { 
     		   
     			if ( (cutofftime1 != null ) && (!cutofftime1.equals("") )  &&(cutofftime2 != null ) && (!cutofftime2.equals("") )  )  { 
     				cdl1 = cutofftime1.replace(":","").toInt
     				cdl2 = cutofftime2.replace(":","").toInt 
     				val cal = Calendar.getInstance();
     				val currTime =  (timeFormat.format(cal.getTime()).replace(":","")).toInt

     				log.debug(" validateCutoffTime2: cutofftime1:"+cdl1+" cutofftime2:"+cdl2)
     				if(    ( currTime > cdl1 ) && ( cdl2  > cdl1 && currTime < cdl2 ) ){
     						blnResult= true
     				}
     			}
     	  }else{blnResult=true} 
          blnResult
    }// end of validateCutoffTime2  
*/  
  
  /* def setCutOffTimesInYellowPanel() {
    // pageParam.set("cutOffTime1", selFLEnty.cutOffTime1); pageParam.set("cutOffTime2", selFLEnty.cutOffTime2) 
     
     pageParam.set("cutOffTime1", selFLEnty.cut); pageParam.set("cutOffTime2", selFLEnty.cut)
     var paramOrdDay:Date =null
     if (pageParameters.get("paramOrdDay").toString().trim().equals(""))paramOrdDay  = null
		  else paramOrdDay      = DateUtil.dateFormat.parse(pageParameters.get("paramOrdDay").toString())
		  
  //    blnCutOffTime1 = validateCutoffTime(lb(0),paramOrdDay)  //For cutoff time  1
           blnCutOffTime2 = validateCutoffTime(lb(1),paramOrdDay)
           
           val cutoff=selFLEnty.cut
           blnCutOffTime1=validateCutoffTime_new(cutoff)
          
           
            blnCutOffTime2 = validateCutoffTime_new(cutoff)
     yellowPanel.vCutOffTime_= (pageParam.get("cutOffTime1"))
    // yellowPanel.vCutOffTime2_=(pageParam.get("cutOffTime2"))
  }*/
   
   /**
    * This method will set Release times for cut of time 1 & 2.
    */
  /* def setReleaseTimes(){
        storeQtyGlue.setReleaseTime(selFLEnty,1)
        storeQtyGlue.setReleaseTime(selFLEnty,2)
        rootPageParameters.set("relTime1", selFLEnty.releaseTime1)
	    rootPageParameters.set("relTime2", selFLEnty.releaseTime2)
	    yellowPanel.relTime1_= (pageParam.get("relTime1"))
        yellowPanel.relTime2_=(pageParam.get("relTime2"))
  }*/
   
   def doInitailize(hmPrices:HashMap[ArtVarGeb,(Float,Boolean,Float,Float,Float,Float,String,String,String,Boolean,Int,Float,Float,Float)],isFromRefresh:Boolean = false) = {
     
	  /* Initialise the variables */
	   blnRlease1Status = false
	   blnRlease2Status = false
	   blnOrdQty1Exists = false
	   blnOrdQty2Exists = false
	   blnHistoryOrdDate = false

	   /* To know the data fetching/browing is for history or for current business day */ 
	   val dateFormat = DateUtil.dateFormat
	   blnHistoryOrdDate = !(DateUtil.isSameDay(selFLEnty.ordDay,DateUtil.getDate (dateFormat.format(DateUtil.getCurrentDate()))) || selFLEnty.ordDay.after(DateUtil.getDate(dateFormat.format(DateUtil.getCurrentDate()))))
		 /*Set cutoff times to selected filter entity*/
	     lb=getCutOffTimes(rootPageParameters.get("paramPUAR").toInt,rootPageParameters.get("paramSL").toInt,selFLEnty.storeHierLfd )
	    
	   	 if(lb.size > 0) {
		       selFLEnty.cutOffTime1_=(lb(0))
		       selFLEnty.cutOffTime2_=(lb(1))
		 }
	    
		 var hmArtList = new HashMap[ArtVarGeb,StoreQtyArticleEntity]
	     try {
	    	 val sqOrdInfoList = storeQtyGlue.getSQOrdEntities(selFLEnty, session.userId(),hmPrices, isFromRefresh)
	    	 hmArtList = sqOrdInfoList._1
	    	 hmSQSGEntities = sqOrdInfoList._2
         setStatus4CotNdRel(hmArtList)
	          	    	 
	     }catch {
	     		case e: Exception => log.error(" Loading article is failed :" ,e)
	     		hmArtList = new  HashMap[ArtVarGeb,StoreQtyArticleEntity]
	     }
	     	
	 	/*
	 	 * Sorting the articles by article Number
	 	 */
	     if (!hmArtList.isEmpty) {
		 		val tempSeq = hmArtList.toSeq.sortBy(r => ( r._2.artNr,r._2.varNr,r._2.gebiNr ))
		 		
		 		tempSeq.foreach(ele => {
		 		  masterLbOrds.append(ele._2)
		 		})
	 	 }	
 
 
   }  // end of doInitailize
   
   /**Set Release button status and status of COT is expired or not*/
  def setStatus4CotNdRel(hmArtList:HashMap[ArtVarGeb,StoreQtyArticleEntity])  {
    hmArtList.map(_._2).groupBy(_.projetId).foreach(ele => {
        val currTime = DateUtil.currentLocaleTime()
        if (ele._2.head.cot1 < currTime) {
          ele._2.map(_.isCot1Over = true)
        }
        if (ele._2.head.cot2 != null && ele._2.head.cot2.size > 0 && ele._2.head.cot2 < currTime) ele._2.map(_.isCot2Over = true)
      })
      blnOrdQty1Exists = hmArtList.map(_._2).filter(ele => ele.isArtEligible4Ord1 && (ele.ordQty1 > 0 || ele.multiordQty2 >0 || ele.multiordQty3 >0 || ele.multiordQty4 >0)).size > 0
  }
def getAutoExport(): AutoExport = {
    if (export == null) export = new AutoExport()
    export
  }
}// end of StockQtyScreen