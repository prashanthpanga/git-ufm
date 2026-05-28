package net.metrosystems.ufm.stockordercorr

import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.mutable.{ArrayBuffer, HashMap, ListBuffer}
import scala.util.control.Breaks.{break, breakable}
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.model.Model
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.{RootApp, RootWebpage}
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.stockorder.entity.StkOrdReportDisplayEntity
import net.metrosystems.ufm.stockordercorr.comp.{StockOrderCorrPanel, StockOrderCorrYellowPanel}
import net.metrosystems.ufm.stockordercorr.entity.{StkOrdCorrArticleEntity, StkOrdCorrGlue, StkOrdCorrSelectedFilterEntity}
import net.metrosystems.base.web.RootAppConstants

class StockOrderCorrScreen (val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  log.debug("creating StockOrderCorrScreen")
  var tranEnd = ""
  
  var socGlue = new StkOrdCorrGlue()    
  var lbArtList = new ListBuffer[StkOrdCorrArticleEntity]  
    
  /* variables to Enable/Disable the Images */
  var filterImg = false
  var orderImg = false
  var modeImg = false
 /* Variables which will be used in onConfigure */
  var isOrdBlockVisible = false
  val stkOrdCorrUserRole =  getStkOrdCorrUserRole

 /* 
  * Holds the Store Order Report data, that will be accessed in the Store Order 
  */
  var lbReport = new ListBuffer[StkOrdReportDisplayEntity]
  val session = getSession().asInstanceOf[RootSession]

  /* 
   * Retrieve the selected filter entity from supplier communication screen on return
   */
  val preSelFlEnty =  new UFMUtils().getStockAssignFilter(session.userId())
 
  /* Show Title */
  def pageCaption: String = getKeyVal("mainmenu_stock_order_corr")
  
  /* Title in Browser Bar */
  override def title = getKeyVal("mainmenu_stock_order_corr")

  /* Button panel*/ 
  def buttonPanel = getButtonPanel  

  var btnPanel:StockOrderCorrButtonAction = null	
  
 /**
  *  To make the button panel call singleton 
  */
  def getButtonPanel(): StockOrderCorrButtonAction = {
	/* Check create an instance of button panel */
	log.debug("Create an instance of stock order button panel")
	if(btnPanel == null) btnPanel = new StockOrderCorrButtonPanel("buttonPanel", this)
	btnPanel
  }//end of getButtonPanel   
  
  /* Filter -- Yellow Panel */
  def yellowPanel = getYellowPanel
  var yelPanel:StockOrderCorrYellowPanel = null
  
 /**
  * To make the Yellow panel call singleton 
  */
  def getYellowPanel(): StockOrderCorrYellowPanel = {
	 if(yelPanel == null) { yelPanel = new StockOrderCorrYellowPanel("yellowPanel", pageParam, this) } 
	 	yelPanel
  }
  
  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(false)
  add(img)
  
  var validate = new StockOrderCorrValidation(this)
    
  /* The lazy val is initialized on demand when first time they are used.
   * The pageParam variable calls determinePageParam method to set all the 
   * parameters that are needed for ToatalOrderAmount. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method.
   */
  lazy val pageParam = determinePageParam

  def determinePageParam = {
   
//      /* Userid is given ONLY on calls from legacy system. It will be stored in Session and removed from PageParameter
//       * ( Option(rootPageParameters.get("userid")).getOrElse("").toString().size != 0)
//       */
//    
//      if (Option(rootPageParameters.get("locale").toString()).getOrElse("").size != 0) {
//    	  val (language, country) =  Option(rootPageParameters.get("locale").toString()).get.replace("_", "").splitAt(2)     
//    	  log.debug("got Locale: Language: " + language +", Country: " + country  )
//    	  getSession().setLocale(  new Locale( language, country ))
//      } 
    
	  if(Option(rootPageParameters.get("userid").toString()).getOrElse("").size != 0) {
	    /* Initial values assigned to Stock Order */	
	    val sdf = RootApp.dateFormat
	    
	    
	    //20120907:BSR:on opening the filter from the menu, order day and delivery day from and delivery day until should be empty 
	    /* The Order day is set to current date */
	    val paramOrdDay = ""//session.dateFormat format new Date(System.currentTimeMillis())
	    /* The Del day is set to current date + 1 */
	    var paramDelDay = "" //session.dateFormat format (DateUtil.getNextDayDate())
	    
	    /* Capture the selected puar from the session 
	     * QC 20811
	     * */
	      val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
	      val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false =>  rootSession.getEksg() }
	      rootPageParameters.set("paramPUAR", selPuar)
            	    
	    /* The Supplier Nr is null */
	    rootPageParameters.set("paramSupplierNr", "")

	    /* Capture the selected assortment from the session 
	     * QC 20811
	     * */ 
	      val selAssort = if (rootSession.capture.get(rootSession.sel_assort).isDefined) rootSession.capture.get(rootSession.sel_assort).get + "" else ""
	      val reqAssortment = getPuarAssortment(selPuar,rootSession.userAssortments,selAssort)
	      /*val reqAssortment = (!selAssort.trim().equals("")) match{
	        case true => {
	          (rootSession.userAssortments.filter(assrtEnty => assrtEnty.puar == selPuar).filter(assrtEnty => assrtEnty.assrtName.trim().equals(selAssort)).size > 0) match{
	        case true  => selAssort 
	            case false => rootSession.userAssortments.filter(assrtEnty => assrtEnty.puar == selPuar).head.assrtName
	          }
	        }
	        case false => "" 
	      }*/
	      rootPageParameters.set("paramAssortment", reqAssortment)
	      
	    rootPageParameters.set("paramOrdDay", paramOrdDay)
	    rootPageParameters.set("paramDelDayFrom", paramDelDay)
	    rootPageParameters.set("paramDelDayUntil", paramDelDay)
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
	      * */
	     val selAssortStrValue = rootPageParameters.get("paramAssortment")
	     val reqAssortment = (selAssortStrValue.isNull() ) match { 
	          case true => ""  
	          case false => selAssortStrValue.toString() }
	     rootSession.capture.put(rootSession.sel_assort,   reqAssortment)
	      	    
	    rootPageParameters
	  } //end of user id check.
   }//end of determinePageParam 


  /**
   * To get the StockAssignSelectedEntity, with the selected values in the setfilter dialog
   */
  def getSelFilterEntity(): StkOrdCorrSelectedFilterEntity = {
     var entity:  StkOrdCorrSelectedFilterEntity = null
    try {
      val isFromFilter = pageParameters.get("isFromfilter").toString
      log.debug("isFromFilter:"+isFromFilter+" preSelFlEnty:"+preSelFlEnty)
      if (isFromFilter != null && isFromFilter.equals("true")  ) {
    	  var paramAssortment = ""
    	  var paramDelDayFrom: Date= null
          var paramDelDayUntil: Date= null
          var paramOrdDay: Date= null              
          var paramSupplierNr = ""
          var paramSupplierName = ""

          /* main filter criteria */
		  val paramPUAR          = pageParameters.get("paramPUAR").toString()
		  if (pageParameters.get("paramAssortment").toString().trim().equals("")) paramAssortment = ""  
		  else paramAssortment    = pageParameters.get("paramAssortment").toString()

   		  if (pageParameters.get("paramOrdDay").toString().trim().equals(""))paramOrdDay  = null
		  else paramOrdDay      = DateUtil.dateFormat.parse(pageParameters.get("paramOrdDay").toString())
 		  
		  
		  if (pageParameters.get("paramDelDayFrom").toString().trim().equals(""))paramDelDayFrom  = null
		  else paramDelDayFrom      = DateUtil.dateFormat.parse(pageParameters.get("paramDelDayFrom").toString())

   		  if (pageParameters.get("paramDelDayUntil").toString().trim().equals(""))paramDelDayUntil  = null
		  else paramDelDayUntil      = DateUtil.dateFormat.parse(pageParameters.get("paramDelDayUntil").toString())
		  
 		  if (pageParameters.get("paramSupplierNr").toString().trim().equals(""))paramSupplierNr  = null
		  else paramSupplierNr      = pageParameters.get("paramSupplierNr").toString()

 		  if (pageParameters.get("paramSupplierName").toString().trim().equals(""))paramSupplierName  = null
		  else paramSupplierName      = pageParameters.get("paramSupplierName").toString()
		  
		  val paramProjectId     = pageParameters.get("paramProjectId").toString()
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
		  log.debug("Assortement:"+paramAssortment+"\tPUAR:"+paramPUAR+"\tProjectID:" + paramProjectId+"\tDelDayFrom :"+paramDelDayFrom+"\tDelDayUntil:"+paramDelDayUntil+"\tparamOrdDay:"+paramOrdDay)
          
         /* Additional filter criteria */
	      val paramSgNr           = pageParameters.get("paramSgNr").toString
	      val paramArtNr          = pageParameters.get("paramArtNr").toString()
	      val paramSubsysNr       = pageParameters.get("paramSubsysNr").toString()
	      val paramArtDesc        = pageParameters.get("paramArtDesc").toString()
//	      val paramRemstkcriteria = pageParameters.get("paramRemstkcriteria").toString()
	      val paramOrdNr          = pageParameters.get("paramOrdNr").toString()	 
        tranEnd = pageParameters.get("tranEnd").toString()
	      
         /* Create the selected criteria, with selected information */
         entity =  StkOrdCorrSelectedFilterEntity(paramPUAR.toInt,paramProjectId.toInt,paramAssortment, paramDC,paramSupplierNr
        		 							  ,paramSupplierName,paramSgNr,paramArtNr,paramSubsysNr,paramArtDesc,null,paramOrdNr
        		 							  ,paramOrdDay,paramDelDayFrom,paramDelDayUntil,selectedVals )          
         /* To set the logged in user id */
         entity.loggedInUserID_=(getLoggedInUserID())
         //entity.projetVlXdId_=(stAssArtGlue.getProjectVlXdId(projIdInt))

        filterImg = validate.isAdlFilterCriteriaExists(entity)

        /** setting the selected puar and assortment into rootsession */
        rootSession.capture.put(rootSession.sel_puar, paramPUAR.toInt)
        rootSession.capture.put(rootSession.sel_assort,paramAssortment)

      }
      
    } catch {
      case e: Exception => log.debug("getSelFilterEntity failed:" ,e); 
    } //end of try

    return entity
    
  } //end of getSelFilterEntity

  
  val selFLEnty =  getSelFilterEntity
  /*Create an empty list and then re-assign the list with doInitialiye method*/
  var masterLbOrds:ListBuffer[StkOrdCorrArticleEntity] = new ListBuffer[StkOrdCorrArticleEntity]()
  if(selFLEnty != null){
     try {
    	 lbArtList = socGlue.getOrdEntities(selFLEnty)
     	}catch {
     		case e: Exception => log.error(" Loading article is failed :" ,e)
     		lbArtList = new  ListBuffer[StkOrdCorrArticleEntity]
     		showMsg  ("Article Information Not Loaded =>  "+e,  "error")
     		
      }
     masterLbOrds.appendAll(lbArtList)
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
  } //end of setVisibilityStatus 	
  
  
  /* Main WebMarkup Container */	
  val ordBlock = new WebMarkupContainer("socwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(isOrdBlockVisible)
    }
  } //end of artDcBlock wmc def   
  ordBlock.setOutputMarkupId(true)
  ordBlock.setOutputMarkupPlaceholderTag(true)  
  add(ordBlock)

  val socPanel = new StockOrderCorrPanel("socpanel",masterLbOrds.toList,this)
  ordBlock.add(socPanel)
  
  /* Set the visibility based on result taken */
  setVisibilityStatus
  /* End of Integration */

  override def onInitialize() {
    log.info("Entering onInitialize()")
    super.onInitialize()
    log.info("Leaving onInitialize()")
    if (tranEnd != "" && tranEnd != null) {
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
   * To respond to the button panel save button action
   */
  def doUpdOrders(target: AjaxRequestTarget) {
    log.debug("Stock Orders doSaveOrders called......")
    var blnNegGr = true
    
    try{
      
     /*
      * check any negative grQty entered.If negative grQty given  do not save the quantities.
      */

      breakable{	  
	     socPanel._masterList.foreach(artEle => {
	       if (  artEle.grQty !=None && artEle.grQty.asInstanceOf[Option[Float]].get < 0f ) {
		         blnNegGr = false
	 		     break
		        } 
         })
      } // end of breakable     
     
       
       if (blnNegGr ) {
			val result  = socGlue.doUpdate(socPanel._masterList,selFLEnty)
			log.debug(" doSaveOrders() result:"+result)
			result match {
			  case 0  => log.debug("Orders updated successfully ")
			  case -1 => showErrorMsg("Orders updated aborted", target)
			}// end of match
       		doRefresh(target)
       }else {
         showError("grQtyStkCorr", target)
       }// end of if  check
         
      }catch {			
    	 case e:Exception => {
		   log.debug(" doUpdOrders () save failed " ,e)
		   showErrorMsg("Orders updated Aborted "+e, target)
    	}	
      }	 
    
  }//end of doUpdOrders  
  
 
  /**
   * Respond on button panel refresh button
   * To refresh/sync the data with DB, unsaved changes are lost
   */
	def doRefresh(target: AjaxRequestTarget) {
		try {
			log.debug("In doRefresh")
			//masterArtDcStList.clear()
			//masterArtDcStList.appendAll(stkOrdGlue.getStkOrdEntities(selFLEnty).values)
			/* To set the save button status */
            btnPanel.setSaveBtnStatus(false, target)
            /*Reload the stock order screen*/
            pageParameters.remove("tranEnd", RootAppConstants.TRANS_END)
            setResponsePage(classOf[StockOrderCorrScreen], pageParameters)
            
		} catch {
			case e: Exception => {
				log.error("while doing doRefresh screen:" ,e)
			}
		}//end of try
	}//end of doRefresh
  
  /**
  * To know whether the logged in user capable of read and write operations or only read or no access
  * In no access case we should not give the menu item itself.
  */
  def getStkOrdCorrUserRole() = {
    var lbUsrRoles: ListBuffer[Int] = new ListBuffer()
    var usrRole = UserRole.READ
    try {
      val optUsrEnty = getSession().asInstanceOf[RootSession].userRoles
      optUsrEnty.foreach(ue => lbUsrRoles.append(ue.funcID))
      if (lbUsrRoles.contains(UserRole.ADMIN) || lbUsrRoles.contains(UserRole.SC) || lbUsrRoles.contains(UserRole.CM)) {
        usrRole = UserRole.FULLACCESS
      } else if (lbUsrRoles.contains(UserRole.READ)) {
        usrRole = UserRole.READ
      } else if (lbUsrRoles.contains(UserRole.STORE) || lbUsrRoles.contains(UserRole.STORE2)) {
        usrRole = UserRole.NOACCESS
      }
    } catch {
      case e: Throwable => log.error("getStkOrdUserRole operation is failed:" ,e)
    } finally { log.info("getStkOrdUserRole status:" + usrRole) }

    usrRole
  } //end of getStkOrdCorrUserRole
 
}//end of StockOrderCorrScreen