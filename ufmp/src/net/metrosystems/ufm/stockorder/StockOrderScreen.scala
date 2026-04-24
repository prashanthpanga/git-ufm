package net.metrosystems.ufm.stockorder

import java.util.{ Calendar, Date, Locale }
import scala.annotation.serializable
import scala.collection.JavaConversions.mutableMapAsJavaMap
import scala.collection.mutable.{ ArrayBuffer, HashMap, ListBuffer }
import org.apache.wicket.ajax.{ AbstractDefaultAjaxBehavior, AjaxRequestTarget }
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.markup.repeater.RepeatingView
import org.apache.wicket.model.Model
import org.apache.wicket.request.http.handler.RedirectRequestHandler
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.{ RootApp, RootAppConstants, RootWebpage }
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.stockorder.comp.{ StockOrderPanel, StockOrderReportPanel, StockOrderYellowPanel,StockOrderSupplierRow }
import net.metrosystems.ufm.stockorder.entity.{ StkOrdArticleEntity, StkOrdReportDisplayEntity, StkOrdSelectedFilterEntity, WeekDays }
import net.metrosystems.ufm.suppliercommunication.SCScreen
import net.metrosystems.base.util.DateUtil.{ getLogTime, getLogDuration }
import net.metrosystems.ufm.stockorder.entity.StkOrdGlue
import scala.util.control.Breaks._
import net.metrosystems.ufm.stockorder.comp.StockOrderDelDayPanel
import org.springframework.beans.factory.annotation.Autowired
import org.apache.wicket.spring.injection.annot.SpringBean
import net.metrosystems.ufm.palfactor.service.PalFactorService
import com.google.gson.Gson
import net.metrosystems.ufm.stockorder.entity.StkOrdDCDeldayHolidayEntity
import net.metrosystems.ufm.stockorder.entity.StkOrdSuppMoqEntity
import scala.collection.JavaConversions._
import net.metrosystems.ufm.stockorder.entity.StkOrdHistoricalSalesEntity
import net.metrosystems.ufm.stockorder.entity.StkOrdHistoricalSalesEntity


class StockOrderScreen(val pageParameters: PageParameters = new PageParameters()) extends RootWebpage(pageParameters) {

  log.debug("creating StockOrderScreen")
  
  var tranEnd = ""
  var values = new ListBuffer[StkOrdHistoricalSalesEntity]
  /* variables to Enable/Disable the Images */
  var filterImg = false
  var orderImg = false
  var modeImg = false
var MapOfvalues: HashMap[String, String]=new  HashMap[String,String]()
  /*
   * work with legacy data model
   * release 12.2.000 
   * once legacy process is completed we have to work with new data model
   * i.e uncomment  the below line of code and comment other one  
   */
  @SpringBean
  var palFactorService:PalFactorService=_
  //TODO - configure the "glue" with proper DI and turn into service - this is pure crap (blame management :) )
  var stkOrdGlue:StkOrdGlue = new StkOrdGlue(palFactorService)
  // var stkOrdGlue = new StkOrdLegacyGlue() // for release 12.2.000

  var hmArtList = new HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]]

  val stkOrdUserRole = getStkOrdUserRole

  val session = getSession().asInstanceOf[RootSession]

  /* 
   * Retrieve the selected filter entity from supplier communication screen on return
   */
  val preSelFlEnty = new UFMUtils().getStockAssignFilter(session.userId())

  /* Show Title */
  def pageCaption: String = getKeyVal("mainmenu_stock_order")

  /* Title in Browser Bar */
  override def title = getKeyVal("mainmenu_stock_order")

  /* Button panel*/
  def buttonPanel = getButtonPanel

  var btnPanel: StockOrderButtonAction = null
  
  val tabIndexStartValue = 1

  /**
   *  To make the button panel call singleton
   */
  def getButtonPanel(): StockOrderButtonAction = {
    /* Check create an instance of button panel */
    log.debug("Create an instance of stock order button panel")
    if (btnPanel == null) btnPanel = new StockOrderButtonPanel("buttonPanel", this)
    btnPanel
  } //end of getButtonPanel   

  /* Filter -- Yellow Panel */
  def yellowPanel = getYellowPanel

  var yelPanel: StockOrderYellowPanel = null

  /**
   * To make the Yellow panel call singleton
   */
  def getYellowPanel(): StockOrderYellowPanel = {
    if (yelPanel == null) { yelPanel = new StockOrderYellowPanel("yellowPanel", pageParam, this) }
    yelPanel
  }

  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(false)
  add(img)

  var validate = new StockOrderValidation(this)

  /* The lazy val is initialized on demand when first time they are used.
   * The pageParam variable calls determinePageParam method to set all the 
   * parameters that are needed for ToatalOrderAmount. If determinePageParam
   * is defined as variable it will not be available to pass it to yellow panel
   * so it is defined as a method.
   */
  lazy val pageParam = determinePageParam

  def determinePageParam = {

    /* Userid is given ONLY on calls from legacy system. It will be stored in Session and removed from PageParameter
       * ( Option(rootPageParameters.get("userid")).getOrElse("").toString().size != 0)
       */

    if (Option(rootPageParameters.get("locale").toString()).getOrElse("").size != 0
      && !(Option(pageParameters.get("isFromComm").toString()).getOrElse("").equals("true"))) {
      val (language, country) = Option(rootPageParameters.get("locale").toString()).get.replace("_", "").splitAt(2)
      log.debug("got Locale: Language: " + language + ", Country: " + country)
      getSession().setLocale(new Locale(language, country))
    }

    if (Option(rootPageParameters.get("userid").toString()).getOrElse("").size != 0
      && !(Option(pageParameters.get("isFromComm").toString()).getOrElse("").equals("true"))) {
      /* Initial values assigned to Stock Order */
      val sdf = RootApp.dateFormat
      /* The Order day is set to current date */
      val paramOrderDay = session.dateFormat format new Date(System.currentTimeMillis())
      /* The Del day is set to current date + 1 */
      var paramDelDay = session.dateFormat format (DateUtil.getNextDayDate())

      /* Capture the selected puar from the session 
	     * QC 20811
	     * */
       
      val selPuarOpt = rootSession.capture.get(rootSession.sel_puar)
      val selPuar = (selPuarOpt != None) match { case true => checkEksg(selPuarOpt.get.asInstanceOf[Int]); case false => rootSession.getEksg() }
      rootPageParameters.set("paramPUAR", selPuar)

      /* The Supplier Nr is null */
      rootPageParameters.set("paramSupplierNr", "")
      

      /* Capture the selected assortment from the session 
	     * QC 20811
	     * */
      val selAssort = if (rootSession.capture.get(rootSession.sel_assort).isDefined) rootSession.capture.get(rootSession.sel_assort).get + "" else ""
      val reqAssortment = getPuarAssortment(selPuar, rootSession.userAssortments, selAssort)
      rootPageParameters.set("paramAssortment", reqAssortment)

      rootPageParameters.set("paramOrderDay", paramOrderDay)
      rootPageParameters.set("paramDelDayFrom", paramDelDay)
      rootPageParameters.set("paramDelDayUntil", paramDelDay)
      /* On launch of the filter panel , set day of the weeks true */
      rootPageParameters.set("paramCheckAll", true)
      rootPageParameters.set("paramMon", true)
      rootPageParameters.set("paramTue", true)
      rootPageParameters.set("paramWed", true)
      rootPageParameters.set("paramThu", true)
      rootPageParameters.set("paramFri", true)
      rootPageParameters.set("paramSat", true)
      rootPageParameters.set("paramSun", true)
      rootPageParameters.set("paramEntity", "")
      log.debug("created rootPageParameters: " + rootPageParameters)
      rootPageParameters
    } else {
      log.debug("got rootPageParameters: " + rootPageParameters)
      /** verify that the stock order navigation from stock assignment happened otherwise reset session flags to prevent accidental button being shown*/
      if (rootPageParameters.get("hasUserNavigatedToStockOrderFromStockAssignment") == null || rootPageParameters.get("hasUserNavigatedToStockOrderFromStockAssignment").toBoolean() == false) {
       rootSession.hasUserNavigatedToStockOrderFromStockAssignment=false;
       rootSession.hasUserSentStockOrder=false
        
      }

      /* Capture the selected puar and set it to session
	     * QC 20811
	     * */
      val selPuarStrValue = rootPageParameters.get("paramPUAR")
      rootSession.capture.put(rootSession.sel_puar, (selPuarStrValue.isNull()) match { case true => rootSession.getEksg(); case false => (selPuarStrValue.toString().toInt) })

      /* Capture the selected assortment and set it to session 
	       * QC 20811
	       * */
      val selAssortStrValue = rootPageParameters.get("paramAssortment")
      val reqAssortment = (selAssortStrValue.isNull()) match {
        case true => ""
        case false => selAssortStrValue.toString()
      }
      rootSession.capture.put(rootSession.sel_assort, reqAssortment)

      rootPageParameters
    } //end of user id check.
  } //end of determinePageParam 

  /**
   * To get the StockAssignSelectedEntity, with the selected values in the setfilter dialog
   */
  def getSelFilterEntity(): StkOrdSelectedFilterEntity = {
    var entity: StkOrdSelectedFilterEntity = null
    try {
      val isFromFilter = pageParameters.get("isFromfilter").toString
      log.debug("isFromFilter:" + isFromFilter + " preSelFlEnty:" + preSelFlEnty)
      if (isFromFilter != null && isFromFilter.equals("true") && preSelFlEnty == null) {
        var paramAssortment = ""
        var paramDelDayFrom: Date = null
        var paramDelDayUntil: Date = null
        var paramSupplierNr = ""
        var paramSupplierName = ""

        /* main filter criteria */
        val paramPUAR = pageParameters.get("paramPUAR").toString()
        if (pageParameters.get("paramAssortment").toString().trim().equals("")) paramAssortment = ""
        else paramAssortment = pageParameters.get("paramAssortment").toString()

        if (pageParameters.get("paramDelDayFrom").toString().trim().equals("")) paramDelDayFrom = null
        else paramDelDayFrom = DateUtil.dateFormat.parse(pageParameters.get("paramDelDayFrom").toString())

        if (pageParameters.get("paramDelDayUntil").toString().trim().equals("")) paramDelDayUntil = null
        else paramDelDayUntil = DateUtil.dateFormat.parse(pageParameters.get("paramDelDayUntil").toString())

        if (pageParameters.get("paramSupplierNr").toString().trim().equals("")) paramSupplierNr = null
        else paramSupplierNr = pageParameters.get("paramSupplierNr").toString()

        if (pageParameters.get("paramSupplierName").toString().trim().equals("")) paramSupplierName = null
        else paramSupplierName = pageParameters.get("paramSupplierName").toString()

        val paramProjectId = pageParameters.get("paramProjectId").toString()
        val HistorySalesInfo = pageParameters.get("paramHistSaleInfo").toString()
        val paramDC = pageParameters.get("paramDC").toString()
        var selectedVals = ArrayBuffer[String]()
        val paramDcList = pageParameters.get("paramDcList").toString()
        if (paramDcList != null && paramDcList.length() > 0) {
          selectedVals.clear()
          paramDcList.split(",").foreach((s: String) => selectedVals.append(s.trim))
        } else {
          selectedVals.clear()
        }
        log.debug("Selected Filter Criteria:")
        log.debug("Assortement:" + paramAssortment + "\tPUAR:" + paramPUAR + "\tProjectID:" + paramProjectId + "\tDelDayFrom :" + paramDelDayFrom + "\tDelDayUntil:" + paramDelDayUntil)
        
        val paramIsFromSTAS = pageParameters.get("paramIsFromSTAS").toBoolean
        
        /* Additional filter criteria */
        val paramSgNr = pageParameters.get("paramSgNr").toString
        val isFromSTASParamArtNr= rootSession.capture.get("isFromSTASParamArtNr")
        var paramArtNr =  if(isFromSTASParamArtNr != None)rootSession.capture.get("isFromSTASParamArtNr").getOrElse("").toString()
        else pageParameters.get("paramArtNr").toString()
        val isFromSTASParamSubsysNr= rootSession.capture.get("isFromSTASParamSubsysNr")
        var paramSubsysNr = if(isFromSTASParamSubsysNr != None) rootSession.capture.get("isFromSTASParamSubsysNr").getOrElse("").toString
         else pageParameters.get("paramSubsysNr").toString()
        val paramArtDesc = pageParameters.get("paramArtDesc").toString()
        val paramMerchGrp = pageParameters.get("paramMerchGrp").toString()        
        val paramRemstkcriteria = pageParameters.get("paramRemstkcriteria").toString()
        tranEnd = pageParameters.get("tranEnd").toString()      

        /*
		   * Get day of the week
		   * 
		   */
        var paramCheckAll: java.lang.Boolean = pageParameters.get("paramCheckAll").toBoolean
        var paramMon: java.lang.Boolean = pageParameters.get("paramMon").toBoolean
        var paramTue: java.lang.Boolean = pageParameters.get("paramTue").toBoolean
        var paramWed: java.lang.Boolean = pageParameters.get("paramWed").toBoolean
        var paramThu: java.lang.Boolean = pageParameters.get("paramThu").toBoolean
        var paramFri: java.lang.Boolean = pageParameters.get("paramFri").toBoolean
        var paramSat: java.lang.Boolean = pageParameters.get("paramSat").toBoolean
        var paramSun: java.lang.Boolean = pageParameters.get("paramSun").toBoolean
        var paramEntity=pageParameters.get("paramEntity").toString()

        var days = WeekDays(paramMon, paramTue, paramWed, paramThu, paramFri, paramSat, paramSun)

        /*get country from  */
        var paramCountry = pageParameters.get("paramCountry").toString()

        /* Create the selected criteria, with selected information */
        entity = StkOrdSelectedFilterEntity(paramPUAR.toInt, paramProjectId.toInt, paramAssortment, paramDC, paramSupplierNr, paramSupplierName, paramSgNr, paramArtNr, paramSubsysNr, paramArtDesc,paramMerchGrp, paramRemstkcriteria, null, paramDelDayFrom, paramDelDayUntil, selectedVals, paramCheckAll, days, paramCountry)

        entity.paramEntity=paramEntity
                
        /* To set the logged in user id */
        entity.loggedInUserID_=(getLoggedInUserID())
        //entity.projetVlXdId_=(stAssArtGlue.getProjectVlXdId(projIdInt))

        filterImg = validate.isAdlFilterCriteriaExists(entity)

        /** setting the selected puar and assortment into rootsession */
        rootSession.capture.put(rootSession.sel_puar, paramPUAR.toInt)
        rootSession.capture.put(rootSession.sel_assort, paramAssortment)

        
        paramIsFromSTAS match {
          case true => {
            entity.isFromSTAS_=(true)
            val paramArtDCGapQtyMap = session.capture.get("paramArtDCGapQtyMap").get.asInstanceOf[HashMap[ArtVarGeb, ListBuffer[(Int, Float)]]]
            log.info("session  object size " + paramArtDCGapQtyMap.size  )
            entity.artDCGapQtyMap_=(paramArtDCGapQtyMap)
            log.debug("paramIsFromSTAS:" + paramIsFromSTAS + " paramArtDCGapQtyMap:" + paramArtDCGapQtyMap)
          }

          case _ => {
            entity.isFromSTAS_=(false)
            session.capture.remove("paramArtDCGapQtyMap")
          }
        } //end of STAS check.

        /*
        * Call Calendar
        */
        //        val from = Calendar.getInstance()
        //        from.setTime(entity.DelDayUntil)
        //    
        //        val until = Calendar.getInstance()
        //        until.setTime(entity.DelDayFrom)

      } //end of filter from check.
      else if (preSelFlEnty != null) {
        setPageParameters()
        filterImg = validate.isAdlFilterCriteriaExists(preSelFlEnty)

        /* Create the entity, returned from the supplier communication */
        /*
	       entity =  StkOrdSelectedFilterEntity(preSelFlEnty.puar,preSelFlEnty.projektID,preSelFlEnty.assrtName, preSelFlEnty.dcNr,
               preSelFlEnty.suppNr,preSelFlEnty.suppName,preSelFlEnty.sgNr,preSelFlEnty.artNr,preSelFlEnty.subSysNr,preSelFlEnty.artDesc,
               preSelFlEnty.remStkCriteria,null,preSelFlEnty.DelDayFrom,preSelFlEnty.DelDayUntil,preSelFlEnty.dcList,preSelFlEnty.checkAll,
               preSelFlEnty.dayEnt,preSelFlEnty.country )  
*/
        /*
	        * setting selected entity to null ,to avoid the immediate database call 
	        */

        entity = null
        setResponsePage(classOf[StockOrderScreen], pageParameters)

      } //end of else

    } catch {
      case e: Exception => log.debug("getSelFilterEntity failed:" ,e);
    } //end of try

    return entity

  } //end of getSelFilterEntity

  val selFLEnty = getSelFilterEntity
  
     
   val list=  rootSession.convertToObjectStockOrderDCDeldayHolidayEntity()
   if(list!=null)
    list.foreach(ele=>{MapOfvalues.+=(ele.dcNo+":"+ele.delday->ele.selected)})

  /*Create an empty list and then re-assign the list with doInitialiye method*/
  var masterArtDcStList: ListBuffer[StkOrdArticleEntity] = new ListBuffer[StkOrdArticleEntity]()
  if (selFLEnty != null) {
    //masterArtDcStList = doInitialize(stkOrdGrlu.getStkOrdEntities(selFLEnty).values.toList)
    try {
      hmArtList = stkOrdGlue.getStkOrdEntities(selFLEnty)
    } catch {
      case e: Exception =>
        log.error(" Loading article is failed :" ,e)
        hmArtList = new HashMap[ArtVarGeb, ListBuffer[StkOrdArticleEntity]]
        showMsg("Article Information Not Loaded =>  " + e, "error")
    }

    /*
     	 * Sorting the articles by article Number
     	 */
    if (!hmArtList.isEmpty) {
      var liArt = new ListBuffer[StkOrdArticleEntity]()
      hmArtList.foreach(liEle => {
        liEle._2.foreach(ele => {
          liArt.append(ele)
        })
      })

      /* QC20597:*/
      //val tempSeq = liArt.toSeq.sortBy(r => ( r.artNr,r.varNr,r.gebiNr ))

      /*
		     * Sorting the Articles by Article Description
		     * QC22021
		     */
      val tempSeq = liArt.toSeq.sortBy(r => (r.artDesc.trim()))
      tempSeq.foreach(ele => {
        masterArtDcStList.append(ele)
      })

      //      (selFLEnty.isFromSTAS) match {
      //        case true  => {
      //          if(btnPanel.isInstanceOf[StockOrderButtonPanel]) 
      //            btnPanel.asInstanceOf[StockOrderButtonPanel].enableSaveBtn_=(true) 
      //        }
      //        case false => /* Do Nothing */
      //      }

    } // end of if 	     
  }
   values = stkOrdGlue.values
  
  /**
   * For any initialization operations on master list
   */
  def doInitialize(mList: List[StkOrdArticleEntity]): List[StkOrdArticleEntity] = {
    var lbTempMaster = new ListBuffer[StkOrdArticleEntity]()
	log.info(s"${RootAppConstants.TRANS_BEGIN} doInitialize StockOrder process started.")
    try {
      if (mList != null && mList.size > 0) {
        log.info("No of articles (Inclu. supplier ,dc ,delday and order) fetched from the DB:" + mList.size)
      } //end of each article    			  			

      log.debug("Removing operation of orders of all dcs in all artilces are done")

      /* Apply quantity gap filter, on master list */
      var filterEty = getSelFilterEntity

      /* Apply article description filter, on master list */
      var lbArtDescFilter = new ListBuffer[StkOrdArticleEntity]()
      if (filterEty != null && filterEty.artDesc != null && (!filterEty.artDesc.trim().equals(""))) {
        /* Wild card search */

      } //end of existence check.
    } catch {
      case e: Exception => log.error(" Aricle list (Inclu. dc and st) initialization failed:" ,e)
    }
	log.info(s"${RootAppConstants.TRANS_END} doInitialize StockOrder process ended.")
    mList
    //lbTempMaster.toList
  } //end of doInitialize

  override def onInitialize() {
    log.info("Entering onInitialize()")
    super.onInitialize()
    log.info("Leaving onInitialize()")
    if (tranEnd != null) {
      log.info(s"${tranEnd} submitparameters: " + pageParameters)
      pageParameters.remove("tranBegin", RootAppConstants.TRANS_BEGIN)
    }
  }

  def showMsg(msg: String, msgType: String): Unit = {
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
  def doSaveOrders(target: AjaxRequestTarget) {
    log.info("Start: doSaveOrders: Stock Order save clicked"); val startTime = getLogTime
    removeMsg(target)
    doPrintInfo()

    try {
      val result = stkOrdGlue.doSync(masterArtDcStList, selFLEnty)
      log.debug(" doSaveOrders() result:" + result)
      result match {
        case 0 => {
        	log.debug("Orders saved/updated successfully ")
        	doSupplierMoqSave()
        	masterArtDcStList.foreach(_.resetStageChange())
        	
        	// update new order items quantity from DC delivery day header
        	// TODO: pick just modified fields by model state changed
        	var delivDayPanelIter = stoPanelRV.visitChildren(classOf[StockOrderDelDayPanel]).iterator()
        	var delivDayPanel: StockOrderDelDayPanel = null
        	while (delivDayPanelIter.hasNext()){
        		delivDayPanel = delivDayPanelIter.next().asInstanceOf[StockOrderDelDayPanel]
        		target.add(delivDayPanel.currentOrdersQuantity)
        	}
        	doRefresh(target) //UFM-457
        	showInfoMsg(getKeyVal("stockOrderScreen.save.success"), target)
        }
        case -1 => showErrorMsg("Save is aborted", target)
        // case 1  => showMsg  ("Orders are already existing for the given supplier ,dc ,delivery day and assortment combination ", target, "error")
      } // end of match
    } catch {
      case e: Exception => {
        log.debug(" doSaveOrders () save failed " ,e)
        showErrorMsg("Save Operation Aborted " + e.getMessage(), target)
      }
    }
    
    var quantityExist = false;
    btnPanel.setSaveBtnStatus(false, target)
    breakable {
    	masterArtDcStList.foreach(eleEntiy => {
    		if(quantityExist) break
    		eleEntiy.dcEntities.foreach(dcEntity => {
    			if(quantityExist) break
    			dcEntity.delDayEntities.foreach(delDayEnty => {
    				if(quantityExist) break
    				delDayEnty.ordEntities.foreach(ordEnty => {
    					if (ordEnty.ordQty > 0) {
    						quantityExist = true
    						break
    					}
    				})
    			})
    		})
    	})
    }
    
    if (quantityExist) {
      btnPanel.setNotifyBtnStatus(true, target)
      btnPanel.setOrderBtnStatus(true, target)

    } else {
      btnPanel.setNotifyBtnStatus(false, target)
      btnPanel.setOrderBtnStatus(false, target)

    }
    resetFromSTASStockOrderParams()
    
    log.info("End: doSaveOrders: Stock Order save method duration " + getLogDuration(startTime))

  } //end of doSaveOrders
def doSupplierMoqSave()
  {
    var supMoqListAdd = new ListBuffer[StkOrdSuppMoqEntity]
        	var supMoqListUpd = new ListBuffer[StkOrdSuppMoqEntity]
        	 var artSupList = stkOrdGlue.getSupplierArtMoqDetails()
           masterArtDcStList.foreach(sup=>{
             var qty = false
           sup.suppEntities.foreach(ele=>{ 
             sup.dcEntities.foreach(dcEnty=>{
               dcEnty.delDayEntities.foreach(delDayEnty=>{
                 delDayEnty.ordEntities.foreach(ordEnty=>{
                   if(ordEnty._ordQty>0f){
                   qty = true}
                 })
               })
             })
             if(ele.isSUpMoqModified&&qty){
           var supMoq = StkOrdSuppMoqEntity(sup.artNr,sup.varNr,sup.gebiNr,ele.suppNr,ele.moq)
           val compareArtSupplierString = sup.artNr.toString() + sup.varNr.toString() + sup.gebiNr.toString() + ele.suppNr.toString()
           if(artSupList.contains(compareArtSupplierString))
           {
             supMoqListUpd.append(supMoq)
           }
           else
           {
             supMoqListAdd.append(supMoq)
           }          
           }
          })
         })
         val ResultAdd = stkOrdGlue.insSupplierMoq(supMoqListAdd,selFLEnty)
         val ResultUpd = stkOrdGlue.updSuppArtMoq(supMoqListUpd,selFLEnty)
  }

  /**
   * To respond to the button panel Notify button action
   */
  def doNotifyOrders(target: AjaxRequestTarget) {
    log.info("Start: doNotifyOrders: Stock Order notify clicked"); val startTime = getLogTime
    removeMsg(target)
    /* Disable the save button */
    btnPanel.setSaveBtnStatus(false, target)

    /* The below code is required to save the orders before calling supplier communication
     * screen in case any newly placed or existing orders available for save
     */
    if (this.isArtListModified()) {
      stkOrdGlue.doSync(masterArtDcStList, selFLEnty)
    }

    /*rebuild the masterArtDcStList*/

    masterArtDcStList.clear()
    val artMD = stkOrdGlue.getStkOrdEntities(selFLEnty)
    artMD.foreach(liEle => {
      liEle._2.foreach(ele => {
        masterArtDcStList.append(ele)
      })
    })
    
    val conMsg = getKeyVal("ConfirmNotify")
    var blnDataExists = isUnSelArtExists()

    if (blnDataExists) {
      log.debug("blnDataExists:" + blnDataExists)
      blnDataExists = false
      //target.appendJavaScript("alert('"+conMsg+"');")
      target.prependJavaScript("alert('" + conMsg + "'); " + callBackNotifyBehavior.getCallbackScript()) //$(location).attr('href','http://google.de');");
    } else {
      /* Call the Supplier communication screen and pass the mode
       * as argument.
       */
      callSupplierComm(RootAppConstants.NOTIFY_MODE)
    }
    log.info("End: doNotifyOrders: Stock Order Notify method duration " + getLogDuration(startTime))
  } //end of doNotifyOrders

  val callBackNotifyBehavior = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {

      /* Call the Supplier communication screen and pass the mode
      * as argument.
      */
      callSupplierComm(RootAppConstants.NOTIFY_MODE)
    }
  }
  this add callBackNotifyBehavior

  /**
   * Send the orders to the supplier communication screen.
   * mode: Notify/Order
   */
  def callSupplierComm(mode: String) = {
    /*var scHead   = "" //  "puar,salesLineHierId,salesLineNr,dcNr,dtFmt.format(orderDate),dtFmt.format(delDate),dtFmt.format(delDateUntil)"
    var scOrders = "" //"orderNr1,orderNr2,..."

    Prepare the required orders  for the supplier communication screen       
    val lbHeadAndOrds = prepareOrders(masterArtDcStList)
    if(lbHeadAndOrds.size >= 2) { scHead = lbHeadAndOrds(0); scOrders  = lbHeadAndOrds(1) }
    
    log.debug(" scHead:"+scHead)
    log.debug(" scOrders:"+scOrders)
    
     Call the supplier communication notify screen here.
    val appUrl = session.appURL
    val legacyUrl = appUrl.substring(0, appUrl.indexOf("/new"))
    val utils = new UFMUtils()
    val menu = "call_supplier_comunication"
    val url = legacyUrl + "/new.do?menu=" + menu + "&locale=" + session.getLocale().toString()
    //Set the header data as given below
    val dtFmt = RootApp.dateFormat

    Set the required data
    utils.postCommunicationData(scHead, scOrders, mode, session.userId())
    Set the selected filter entity
    utils.setStockAssignFilter(session.userId(),selFLEnty)
    
    //Call Supplier Communication
    log.debug("calling Suppl Communication with following URL: " + url)
    getRequestCycle().scheduleRequestHandlerAfterCurrent(new RedirectRequestHandler(url))    */

    log.debug("callSupplierComm from Stock Order on " + mode)

    var submitParameters: PageParameters = new PageParameters
    val dtFmt = RootApp.dateFormat
    val tempDCLb = new ListBuffer[Long]
    val tempOrdLb = new ListBuffer[Long]
    val orders = new StringBuffer()

    submitParameters.set("paramMode", mode)
    submitParameters.set("paramView", RootAppConstants.STOCK_ORDER_NEW)
    submitParameters.set("paramOrdType", RootAppConstants.STOC_TYP)

    submitParameters.set("paramPuar", selFLEnty.puar)

    masterArtDcStList.foreach(artEle => {
      artEle.dcEntities.foreach(dcEle => {
        if (tempDCLb.isEmpty) {
          tempDCLb.append(dcEle.dcSuppNr)
          submitParameters.set("paramSlHierNo", dcEle.hierLfd)
          submitParameters.set("paramSlNo", dcEle.salesLineNr)
          if (selFLEnty.dcList.size > 1) submitParameters.set("paramDcNo", "EMPTY")
          else submitParameters.set("paramDcNo", dcEle.dcSuppNr)
        }
        dcEle.delDayEntities.foreach(ddEle => {
          ddEle.ordEntities.foreach(ordEle => {
            if (ordEle.ordNr > 0 && !tempOrdLb.contains(ordEle.ordNr)) {
              orders.append(ordEle.ordNr).append(",")
              tempOrdLb.append(ordEle.ordNr)
            } // end of if
          }) // end of ord loop
        }) // end of delday loop    	     

      }) // end of dc
    })

    submitParameters.set("paramOrdDate", dtFmt.format(DateUtil.getCurrentDate()))
    submitParameters.set("paramdelDate", dtFmt.format(selFLEnty.DelDayFrom))
    submitParameters.set("paramDelDateUntil", dtFmt.format(selFLEnty.DelDayUntil))

    if (orders != null && orders.length() > 0) {
      orders.deleteCharAt(orders.lastIndexOf(","))
    }
    submitParameters.set("paramOrdNoInCondition", orders.toString())
    pageParameters.set("paramOrdNoInCondition", orders.toString())
    tempDCLb.clear()
    tempOrdLb.clear()
    pageParameters.set("paramMode", mode)

    log.info("Submit parameters for nagavation to supplier communication screen in Stock Order " + submitParameters)
    setResponsePage(classOf[SCScreen], submitParameters.mergeWith(pageParameters))
  } //end of callSupplierComm

  /**
   * Prepare the required orders  for the supplier communication screen
   */
  def prepareOrders_old(mainArtList: ListBuffer[StkOrdArticleEntity]): ListBuffer[String] = {

    val dtFmt = RootApp.dateFormat
    val liResult = new ListBuffer[String]
    val head = new StringBuffer()
    val orders = new StringBuffer()

    val tempDCLb = new ListBuffer[Long]
    val tempOrdLb = new ListBuffer[Long]

    /* HINT: prepare only for one DC 
       * As the supplier communication is able to handle for only one DC,but not for the multiple DC's
       */
    head.append(selFLEnty.puar).append(",")
    mainArtList.foreach(artEle => {
      artEle.dcEntities.foreach(dcEle => {
        if (tempDCLb.isEmpty) {
          tempDCLb.append(dcEle.dcSuppNr)
          head.append(dcEle.hierLfd).append(",")
          head.append(dcEle.salesLineNr).append(",")
          head.append(dcEle.dcSuppNr).append(",")
        }
        if (tempDCLb.contains(dcEle.dcSuppNr)) {
          dcEle.delDayEntities.foreach(ddEle => {
            ddEle.ordEntities.foreach(ordEle => {
              if (ordEle.ordNr > 0 && !tempOrdLb.contains(ordEle.ordNr)) {
                orders.append(ordEle.ordNr).append(",")
                tempOrdLb.append(ordEle.ordNr)
              } // end of if
            }) // end of ord loop
          }) // end of delday loop    	     
        } //end of if block
      }) // end of dc
    }) // end of loop

    head.append(dtFmt.format(DateUtil.getCurrentDate())).append(",")
    head.append(dtFmt.format(selFLEnty.DelDayFrom)).append(",")
    head.append(dtFmt.format(selFLEnty.DelDayUntil))

    /* deleting last character "," from the 	orders StringBuffer */
    if (orders != null && orders.length() > 0) {
      orders.deleteCharAt(orders.lastIndexOf(","))
    }
    liResult.append(head.toString())
    liResult.append(orders.toString())
    tempDCLb.clear()
    tempOrdLb.clear()

    liResult
  } // end of prepareOrders
  /**
   * Prepare the required orders  for the supplier communication screen
   */
  def prepareOrders(mainArtList: ListBuffer[StkOrdArticleEntity]): ListBuffer[String] = {

    val dtFmt = RootApp.dateFormat
    val liResult = new ListBuffer[String]
    val head = new StringBuffer()
    val orders = new StringBuffer()

    val tempDCLb = new ListBuffer[Long]
    val tempOrdLb = new ListBuffer[Long]

    /* 
       * Prepare the orders for the multiple DC's.
       * If more than one dc exists set the dc parameter as blank
       * other wise set the dc number  as parameter.
       */

    head.append(selFLEnty.puar).append(",")

    mainArtList.foreach(artEle => {
      artEle.dcEntities.foreach(dcEle => {
        if (tempDCLb.isEmpty) {
          tempDCLb.append(dcEle.dcSuppNr)
          head.append(dcEle.hierLfd).append(",")
          head.append(dcEle.salesLineNr).append(",")
          if (selFLEnty.dcList.size > 1) head.append(",")
          else head.append(dcEle.dcSuppNr).append(",")
        }
        dcEle.delDayEntities.foreach(ddEle => {
          ddEle.ordEntities.foreach(ordEle => {
            if (ordEle.ordNr > 0 && !tempOrdLb.contains(ordEle.ordNr)) {
              orders.append(ordEle.ordNr).append(",")
              tempOrdLb.append(ordEle.ordNr)
            } // end of if
          }) // end of ord loop
        }) // end of delday loop    	     

      }) // end of dc
    }) // end of loop

    head.append(dtFmt.format(DateUtil.getCurrentDate())).append(",")
    head.append(dtFmt.format(selFLEnty.DelDayFrom)).append(",")
    head.append(dtFmt.format(selFLEnty.DelDayUntil))

    /* deleting last character "," from the 	orders StringBuffer */
    if (orders != null && orders.length() > 0) {
      orders.deleteCharAt(orders.lastIndexOf(","))
    }
    liResult.append(head.toString())
    liResult.append(orders.toString())
    tempDCLb.clear()
    tempOrdLb.clear()

    liResult
  } // end of prepareOrders  

  /**
   * To respond to the button panel Order button action
   */
  def doSendOrders(target: AjaxRequestTarget) {

    log.info("Start: doSendOrders: Send Order Stock Order clicked"); val startTime = getLogTime
    removeMsg(target)
    /* Disable the save button */
    btnPanel.setSaveBtnStatus(false, target)

    /* The below code is required to save the orders before calling supplier communication
     * screen in case any newly placed or existing orders available for save
     */
    if (this.isArtListModified()) {
      stkOrdGlue.doSync(masterArtDcStList, selFLEnty)
    }
    stkOrdGlue.doDeleteZeroQuantity
    /*rebuild the masterArtDcStList*/
    masterArtDcStList.clear()
    val artMD = stkOrdGlue.getStkOrdEntities(selFLEnty)
    artMD.foreach(liEle => {
      liEle._2.foreach(ele => {
        masterArtDcStList.append(ele)
      })
    })

    val conMsg = getKeyVal("ConfirmOrders")
    var blnDataExists = isUnSelArtExists()
    if (blnDataExists) {
      log.debug("blnDataExists:" + blnDataExists)
      blnDataExists = false
      //target.appendJavaScript("alert('"+conMsg+"');")
      session.hasUserSentStockOrder = true
      target.prependJavaScript("alert('" + conMsg + "'); " + callBackOrdBehavior.getCallbackScript()) //$(location).attr('href','http://google.de');");
    } else {

      val session = getSession().asInstanceOf[RootSession]
      session.hasUserSentStockOrder = true
      /* Call the Supplier communication screen and pass the mode
      * as argument.
      */
      callSupplierComm(RootAppConstants.SEND_ORDER_MODE)
    }      
      resetFromSTASStockOrderParams()
      
    log.info("End: doSendOrders: Stock Order Send Order method duration " + getLogDuration(startTime))
  } //end of doSendOrders

  val callBackOrdBehavior = new AbstractDefaultAjaxBehavior() {
    override def respond(target: AjaxRequestTarget) {

      /* Call the Supplier communication screen and pass the mode
      * as argument.
      */
      callSupplierComm(RootAppConstants.SEND_ORDER_MODE)
    }
  }
  this add callBackOrdBehavior

  /**
   * Respond on button panel refresh button
   * To refresh/sync the data with DB, unsaved changes are lost
   */
  def doRefresh(target: AjaxRequestTarget) {
  	removeMsg(target)
	log.info(s"${RootAppConstants.TRANS_BEGIN} doRefresh process started.")
    try {
      pageParameters.set("paramIsFromSTAS", false)
      log.debug("In doRefresh")
      //masterArtDcStList.clear()
      //masterArtDcStList.appendAll(stkOrdGlue.getStkOrdEntities(selFLEnty).values)
      /* To set the save button status */
      btnPanel.setSaveBtnStatus(false, target)
      /*Reload the stock order screen*/
      pageParameters.remove("tranEnd", RootAppConstants.TRANS_END)
      setResponsePage(classOf[StockOrderScreen], pageParameters)

    } catch {
      case e: Exception => {
        log.error("while doing doRefresh screen:" ,e)
      }
    } //end of try
	log.info(s"${RootAppConstants.TRANS_END} doRefresh process ended.")
  } //end of doRefresh

  /* Main WebMarkup Container */
  var stoprvwmc = new WebMarkupContainer("stoprvwmc")
  stoprvwmc.setOutputMarkupId(true)
  stoprvwmc.setOutputMarkupPlaceholderTag(true)
  add(stoprvwmc)

  /* Repeating View for StockOrderPanel */
  var stoPanelRV = new RepeatingView("stoprv")
  stoPanelRV.setOutputMarkupId(true)
  stoprvwmc.add(stoPanelRV)

  /* Tab Index maintenance variables*/
  var ttSupps: Int = 0
  var ttDCs: Int = 0
  var ttDelDays: Int = 0
  var currSuppPos = 0
  var totalDelDaysDc: Int = 0
  
  /* Repeat the Stock Order Panel based on the articles master list*/
  var repeatingViewMap: HashMap[(Int,Int,Int), String]=new HashMap[(Int,Int,Int),String]()
  if (!masterArtDcStList.isEmpty) {
    masterArtDcStList.foreach(ele => {
      ttSupps += ele.suppEntities.size
      ttDCs = ele.dcEntities.size
      ele.dcEntities.foreach(ddEle => {
        ttDelDays = ddEle.delDayEntities.size
      })
    })
    
    totalDelDaysDc = ttDCs * ttDelDays
    
    var orderStartIndex = 0
    var delDayStartIndex = 0
    
    for (stkOrdArtEnt <- masterArtDcStList) {
      val viewID = stoPanelRV.newChildId()
      repeatingViewMap.+=((stkOrdArtEnt.artNr,stkOrdArtEnt.varNr,stkOrdArtEnt.gebiNr) -> viewID)
      stoPanelRV.add(new StockOrderPanel(viewID, VarModel(stkOrdArtEnt), orderStartIndex, delDayStartIndex, this,stkOrdArtEnt,selFLEnty).setOutputMarkupId(true))
      orderStartIndex += stkOrdArtEnt.suppEntities.size
      stkOrdArtEnt.dcEntities.foreach(ddEle => {
    	  delDayStartIndex += ddEle.delDayEntities.size
      })
    }
  } else {
    /*
     * If no data found show the blank page 
     */
    img.setVisible(true)
  }
  
  //reset session with respect to  stas params -IM21208609
  def resetFromSTASStockOrderParams() {
    selFLEnty.isFromSTAS = false;
    selFLEnty.artDCGapQtyMap = new HashMap[ArtVarGeb, ListBuffer[(Int, Float)]];
    session.capture.remove("paramArtDCGapQtyMap")
    pageParameters.set("paramIsFromSTAS", false);

  }

  

  /**
   * To know whether any article status is changed
   */
  def isArtListModified(): Boolean = {
    masterArtDcStList.filter(artEnty => artEnty.isModifed()).size > 0
  }

  /**
   * Print the object information for debug
   */
  def doPrintInfo() {
    masterArtDcStList.foreach(ele => {
      log.debug("Article: " + ele.artNr)
      ele.suppEntities.foreach(supele => {
        log.debug("\tsupplier nr: " + supele.suppNr)
      })
      ele.dcEntities.foreach(dcent => dcent.delDayEntities.foreach(ddent => {
        log.debug("\tdelDay: " + ddent.delDay)
        ddent.ordEntities.foreach(ordent =>
          log.debug("\t\tOrder StateChange:" + ordent.getChangeType + " ordent.ordNr: " + ordent.ordNr + " ordent.suppNr: " + ordent.suppNr + " ordent.ordQty: " + ordent.ordQty + " ordent.ufmPrice: " + ordent.ufmPrice + " ordent.status: " + ordent.ordStatus + " ordent.tid:" + ordent.tid))
      }))
    })
  } //end of doPrintInfo

  /**
   * To know whether the logged in user capable of read and write operations or only read or no access
   * In no access case we should not give the menu item itself.
   */
  def getStkOrdUserRole() = {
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
  } //end of getStkOrdUserRole

  /**
   * Displays the order history report of all the articles fetched from the
   * current filter criteria, for the past 36 days.
   */
  def launchStoreReport() {
    log.debug("calling report query")

    val lbstoreRepArt = stkOrdGlue.getSixWeeksReportData(selFLEnty)

    /* Sets the List of Report Data to be displayed in the Store Report*/
    this.getSession().setAttribute("lbReport", lbstoreRepArt)

    /* Invokes the Store Report */
    setResponsePage(classOf[StockOrderReportPanel])
  } //end of launchStoreReport

   /**
   * Returns the current date minus the no of days requested as parameter
   */
  def returnDate(x: Int): java.util.Date = {
    var dateKey = new Date()
    dateKey = new Date(lpDate.getYear(), lpDate.getMonth(), lpDate.getDate() - x)

    return dateKey
  } //end of returnDate

  var lpDate = DateUtil.getDate(DateUtil.dateFormat.format(new Date()))

  /**
   * Set the page parameters when coming back from supplier communication screen
   */
  def setPageParameters() = {
    /* Get the date format from the root session */
    var dateFormat = getSession().asInstanceOf[RootSession].dateFormat

    /* Get country code */
    val country = getSession().asInstanceOf[RootSession].getLocale().getCountry()

    try {
      if (preSelFlEnty.dcList.size > 0) {
        pageParameters.set("paramDC", preSelFlEnty.dcNr)
      } else {
        pageParameters.set("paramDC", preSelFlEnty.toString())
      }

      if (preSelFlEnty.dcList.size > 0) {
        pageParameters.set("paramDcList", preSelFlEnty.dcList.mkString(","))
      } else {
        pageParameters.set("paramDcList", "")
      }

      pageParameters.set("paramPUAR", preSelFlEnty.puar.toInt)
      if (preSelFlEnty.assrtName != null && !(preSelFlEnty.assrtName.equals(""))) {
        pageParameters.set("paramAssortment", preSelFlEnty.assrtName)
      } else { pageParameters.set("paramAssortment", "") }

      if (preSelFlEnty.suppNr != null && !(preSelFlEnty.suppNr.equals(""))) {
        pageParameters.set("paramSupplierNr", preSelFlEnty.suppNr)
      } else { pageParameters.set("paramSupplierNr", "") }

      if (preSelFlEnty.suppName != null && !(preSelFlEnty.suppName.equals(""))) {
        pageParameters.set("paramSupplierName", preSelFlEnty.suppName)
      } else pageParameters.set("paramSupplierName", "")
      pageParameters.set("paramDelDayFrom", dateFormat format (preSelFlEnty.DelDayFrom))
      pageParameters.set("paramDelDayUntil", dateFormat format (preSelFlEnty.DelDayUntil))

      /* set day of the week  */
      pageParameters.set("paramCheckAll", preSelFlEnty.checkAll)
      pageParameters.set("paramMon", preSelFlEnty.dayEnt.mon)
      pageParameters.set("paramTue", preSelFlEnty.dayEnt.tue)
      pageParameters.set("paramWed", preSelFlEnty.dayEnt.wed)
      pageParameters.set("paramThu", preSelFlEnty.dayEnt.thu)
      pageParameters.set("paramFri", preSelFlEnty.dayEnt.fri)
      pageParameters.set("paramSat", preSelFlEnty.dayEnt.sat)
      pageParameters.set("paramSun", preSelFlEnty.dayEnt.sun)

      /* Additional filter criteria */
      pageParameters.set("paramSgNr", preSelFlEnty.sgNr)
      pageParameters.set("paramArtNr", preSelFlEnty.artNr)
      pageParameters.set("paramSubsysNr", preSelFlEnty.subSysNr)
      pageParameters.set("paramArtDesc", preSelFlEnty.artDesc)
      pageParameters.set("paramMerchGrp", preSelFlEnty.merGroupId)
      pageParameters.set("paramRemstkcriteria", preSelFlEnty.remStkCriteria)

      /* The Order day is set to current date */
      var paramOrderDay = dateFormat format new Date(System.currentTimeMillis())
      pageParameters.set("paramOrderDay", paramOrderDay)

      /* set country code  */
      pageParameters.set("paramCountry", country)

      /* To differentiate whether it is from main screen or from filter */
      pageParameters.set("isFromfilter", "true")
      pageParameters.set("paramProjectId", preSelFlEnty.projektID)
      //pageParam.set("userid",  preSelFlEnty.loggedInUserID)
      pageParameters.set("isFromComm", "true")
      pageParameters.set("paramIsFromSTAS", false)
    } catch {
      case e: Throwable => log.error("Unable to set the selected values pageParameters:" ,e)
    }

  } //end of setPageParameters

  /*
    * Check the unselected article exists for export/ notify for the selected Orders
    */
  def isUnSelArtExists(): Boolean = {
    stkOrdGlue.isUnSelArtExists(hmArtList, selFLEnty)

  }

  def isFromSTAS = (pageParameters.get("paramIsFromSTAS").toBoolean)
}//end of StockOrderScreen