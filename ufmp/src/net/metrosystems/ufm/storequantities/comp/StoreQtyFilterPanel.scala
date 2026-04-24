package net.metrosystems.ufm.storequantities.comp

import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.asScalaSet
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions.mapAsScalaMap
import scala.collection.mutable.ArrayBuffer
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.form.ListMultipleChoice
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSAjaxSettings.convert
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.storequantities.StoreQtyScreen
import net.metrosystems.ufm.storequantities.StoreQtyValidation
import net.metrosystems.ufm.storequantities.entity.FilterGlue
import net.metrosystems.ufm.storequantities.entity.StoreQtyGlue
import net.metrosystems.ufm.storequantities.entity.StoreQtySelectedFilterEntity
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.component.radio.MSAjaxRadioButton
import net.metrosystems.base.web.component.radio.MSAjaxRadioGroup
import scala.collection.mutable.ListMap


class StoreQtyFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, mainPage: StoreQtyScreen) extends MSFilterPanel(id, modal) {

  val validate = new StoreQtyValidation(mainPage)
  /* Get the date format from the root session */
  val dateFormat = getSession().asInstanceOf[RootSession].dateFormat
  val dateFormatDb = RootApp.dateFormat
  val rootSession = getSession().asInstanceOf[RootSession]

  /* HashMaps are maintained to track the selected values */
  val assrtProdutMap = new HashMap[String, Int]
  val assrtPuarMap = new HashMap[String, Int]
  val delDCMap = new HashMap[Date, Date]
  val cutoffMap = new HashMap[Date, Int]
  val assrtNameList = new ListBuffer[String]
  val dcDBList = new ListBuffer[String]
  val delDaySIDList = new ListBuffer[String] //String format of Dates
  val assortTypeMap = new HashMap[String, Int]
  val puarList = new ListBuffer[String]
  val slList = new ListBuffer[String]
  var savedFilterList = new ListBuffer[String]
  var sortDCDBList = new ListBuffer[String]
  var projektID = 0

  var isOrdExp=true
  var isAsstCode=true
  var selectedVals = ArrayBuffer[String]()

  val glue = new StoreQtyGlue()
  val dcMD = RootApp.proxyMD.getDCInfoMap()
  var filterGlue = new FilterGlue()

  dcMD.foreach(eleDC => {
    dcDBList.append(eleDC._2.dcNr.toString())
  })

  /* Get the list of available STORES  w.r.t user roles */
  //val sidList = rootSession.userStores
  var sidList = ListBuffer[String]()
  var storeInfo = ListMap(rootSession.userStoresInfo.toSeq.sortBy(_._1).reverse: _*)
  storeInfo.toList.sortWith((a, b) => a._1 < b._1).map(a => sidList.+=((a._1.toString) + " - " + (a._2)).toString) 

  // Get the list of available promotion value  
  val promoList: ListBuffer[String] = new ListBuffer[String]();
  promoList += ("", RootAppConstants.ON_Promotion, RootAppConstants.NOT_ON_Promotion)
    
  /* Get the Article list (All/Relevant/Irrelevant) */
  var artList: ListBuffer[String] = new ListBuffer[String]();
  artList += ("ALL", RootAppConstants.Unblocked_Articles, RootAppConstants.Blocked_Articles)
  
  /* Get the Article list (All/Mandatory/Non Mandatory) */
  var mandArtList: ListBuffer[String] = new ListBuffer[String]();
  mandArtList += ("ALL",RootAppConstants.MANDATORY, RootAppConstants.N0N_MANDATORY)


  /* Get the list of flowType (bbxd,sd) */
  var flowTypeList: ListBuffer[String] = new ListBuffer[String]();
  flowTypeList += ("", RootAppConstants.BBXD_TYP, RootAppConstants.STAS_TYP, RootAppConstants.BBXD_DSD_TYP, RootAppConstants.DSD_TYP)
  /* Get the Article list (All/Mandatory/Non Mandatory) */
  var blockedList: ListBuffer[String] = new ListBuffer[String]();
  blockedList += (RootAppConstants.blockedListNO,RootAppConstants.blockedListYES)
    
  /*  get store info */
  val storeMD = RootApp.proxyMD.getStoreInfoMap()

  val assortCutoffMap = glue.getCutoffTimes(storeMD)

  
  val asstCodeEksgMap=glue.getAsstCodeValues()
  var assortCutoffList: ListBuffer[(String, String, String)] = null
  var assortmentCutoffList = ListBuffer[String]()
  var assortmentCutoffListWithStatus = ListBuffer[String]()
  var assortmentsOfFinStatusInImport = ListBuffer[String]()
  var assortmentWithSameCot = ListBuffer[String]()

  /* Get the list of saved Filters w.r.t user */
  if (rootSession.userPrefFilterEntity != null && rootSession.userPrefFilterEntity.sqFilterMap.size > 0)
    savedFilterList ++= (rootSession.userPrefFilterEntity.sqFilterMap.keySet().toList.sortBy { ele => ele.toLowerCase() })

  /*
   * Sorting the DC's list$anon$1
   */
  if (dcDBList.size > 0) sortDCDBList = dcDBList.sortWith((a, b) => a.compareTo(b) < 0)

  /* Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)
  
  /* Prepare the PUAR List */
  /*for (pa <- assrtdbList) {
    puarList.append(pa.puar.toString)
  } 
  */
   
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = mainPage.screenPuarList.get("mainmenu_storeorderquantity").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = mainPage.screenPuarList.get("mainmenu_storeorderquantity") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString).distinct.intersect(mainPage.screenPuarList.get("mainmenu_storeorderquantity").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString)
    }
    puarList.appendAll(puars.distinct)
  }
  //end of PUAR list

  /*
  * Get the all the puar and assortments 
  */
  for (assortment <- assrtdbList) {
    assrtProdutMap += (assortment.puar + "-" + assortment.assrtName) -> assortment.projektID
  } //end of assortment list	

  /* Read values from page parameters */
  slList.append(RootApp.vl.toString())

  var paramSL = inputParams.get("paramSL").toString()
  var paramPUAR = inputParams.get("paramPUAR").toString()

  val tempOrdDay = inputParams.get("paramOrdDay").toString()

  var paramOrderDay: Date = null
  if (tempOrdDay != null && !tempOrdDay.equals("")) {
    paramOrderDay = dateFormat.parse(tempOrdDay)
  }

  var paramDC = inputParams.get("paramDC").toString()

  val listvalsAsString = inputParams.get("paramDcList").toString()
  if (listvalsAsString != null && listvalsAsString.length() > 0) {
    selectedVals.clear()
    listvalsAsString.split(",").foreach((s: String) => selectedVals.add(s.trim))
  } else {
    selectedVals.clear()
  }

  val paramSID = inputParams.get("paramSID").toString()
  val paramMerchGrp = inputParams.get("paramMerchGrp").toString()

  /* Additional filter criteria */
  var paramSgNr = inputParams.get("paramSgNr").toString()
  var paramArtNr = inputParams.get("paramArtNr").toString()
  var paramSubsysNr = inputParams.get("paramSubsysNr").toString()
  var paramArtDesc = inputParams.get("paramArtDesc").toString()
  var paramFlowType = inputParams.get("paramFlowType").toString()
  var paramArticlelist = inputParams.get("paramArticlelist").toString()
  var paramMandArticles = inputParams.get("paramMandArticles").toString()
  var paramBlockedArticles = inputParams.get("paramBlockedArticles").toString()
  var paramsSavedFilter = inputParams.get("paramsSavedFilter").toString()
  var paramCommSupp = inputParams.get("paramCommSupp").toString()
  var paramPromo = inputParams.get("paramPromo").toString()
  var paramCot = inputParams.get("paramCOT").toString()
  var paramECOT = inputParams.get("paramECOT").toBoolean()
  var paramIsOrd=inputParams.get("paramIsOrd").toBoolean()
  var paramFutureOrdDay   = inputParams.get("paramOrdDay").toString() 
  /**
   * StoreQtySelectedFilterEntity selected entity value object
   */

  var sqfEnt = StoreQtySelectedFilterEntity(paramsSavedFilter, paramSL,
    paramPUAR, paramSID, paramSgNr, paramArtNr, paramSubsysNr,
    paramArtDesc, paramDC, paramMerchGrp, paramOrderDay, "0", "0", paramFlowType, paramArticlelist, paramCommSupp, paramPromo, selectedVals, paramCot,paramECOT, paramFutureOrdDay,paramMandArticles)

    sqfEnt.isOrd_=(paramIsOrd)
    //sqfEnt.merGroupId_=(paramMerchGrp)
    sqfEnt.blockArtList_=(paramBlockedArticles)
  /**
   *  prepare list with all available cutoff time for the given purchase area
   */
  def buildFreshCutOffList(puar: String,sid:String) {
    
    isAsstCode = asstCodeEksgMap.get(puar.toInt).map(ele => ele._1 != null).get
    
    (assortCutoffMap.contains(puar)) match {
      case true => {
        if((assortCutoffMap.get(puar).get).contains(sid.split("-")(0).trim()))
        assortCutoffList = (assortCutoffMap.get(puar).get).get(sid.split("-")(0).trim()).get
        else
          assortCutoffList = (assortCutoffMap.get(puar).get).get("0").get
        buildFreshAssortMap(assortCutoffList)
      }
      case false => {
        assortmentCutoffListWithStatus.clear()
      }
    }
  }

  if (!sidList.isEmpty )buildFreshCutOffList(paramPUAR, (if(!sqfEnt.sid.isEmpty()) sqfEnt.sid else sidList(0))) 
    
  

  /**
   * prepares assortment cutoff-times map with release status for given cutoff-times list
   * status N - Not released
   * C - Completely released
   * P - Partially released
   */
  def buildFreshAssortMap(fdList: ListBuffer[(String, String, String)]) = {
    if (assortmentCutoffList != null) assortmentCutoffList.clear
    assortmentCutoffListWithStatus.clear
    storeMD.foreach(ele => {
      if (sqfEnt.sid != null && !sqfEnt.sid.equals("") && ele._2.stNr == sqfEnt.sid.split("-").head.trim().toInt) sqfEnt.storeHierLfd = ele._2.stHierLfd.toString
      else if (ele._2.stNr == sidList.head.split("-").head.trim().toInt) sqfEnt.storeHierLfd = ele._2.stHierLfd.toString
    }) // end of foreach
    fdList.foreach(ele => {
      
    if(ele._1!=null)  assortmentCutoffList.+=(ele._1)
     if(ele._2!=null)  assortmentCutoffList.+=(ele._2)
    })
    if(assortmentCutoffList!=null && !assortmentCutoffList.isEmpty){
    assortmentCutoffList = assortmentCutoffList.distinct.sorted
    assortmentCutoffList.foreach(ele => {
      var count = 0
      fdList.foreach(ele1 => {
        if (ele.equals(ele1._1)) {
          assortmentWithSameCot.+=(ele1._3)
          assortmentsOfFinStatusInImport ++= glue.getAssortmentsOfFinStatusInImport(sqfEnt.puar, sqfEnt.storeHierLfd, 1)
        }
        if (ele1!=null && ele.equals(ele1._2)) {
          assortmentWithSameCot.+=(ele1._3)
          assortmentsOfFinStatusInImport ++= glue.getAssortmentsOfFinStatusInImport(sqfEnt.puar, sqfEnt.storeHierLfd, 2)
        }
      })
      assortmentsOfFinStatusInImport = assortmentsOfFinStatusInImport.distinct.sorted
      if (!assortmentsOfFinStatusInImport.isEmpty) {
        assortmentWithSameCot = assortmentWithSameCot.distinct.sorted
        assortmentWithSameCot.foreach(ele => {
          if (assortmentsOfFinStatusInImport.contains(ele)) count = count + 1
        })
      }
      if (count == assortmentWithSameCot.size) count = 1
      else if (count != 0 && count != assortmentWithSameCot.size) count = 2
      count match {
        case 0 => assortmentCutoffListWithStatus.+=(ele + "-N")
        case 1 => assortmentCutoffListWithStatus.+=(ele + "-C")
        case 2 => assortmentCutoffListWithStatus.+=(ele + "-P")
      }
      assortmentWithSameCot.clear
      assortmentsOfFinStatusInImport.clear
    })}
  }

  /**
   * Refreshing the assortment list based on the puar value.
   */
  var assortList:List[AssortmentEntity]=null
  if(assrtdbList!=null)
   assortList = assrtdbList.filter(elePuar => elePuar.puar == paramPUAR.toInt)
  if (assortList.size > 0) buildFreshMap(assortList)

  /**
   * Create Form component and all other components
   * to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)
    
  val mainwmc = new WebMarkupContainer("artlistwmc") {
    override protected def onConfigure() = {
      if(RootApp.isBlockArtReq){
      setVisibilityAllowed(true)
      }else setVisibilityAllowed(false)

    }
  } //end of mainwmc  
  mainwmc.setOutputMarkupId(true)
  mainwmc.setOutputMarkupPlaceholderTag(true)
  form.add(mainwmc)
  
  
  
  val mandWmc = new WebMarkupContainer("mandArtListwmc") {
    override protected def onConfigure() = {
      if(true){
      setVisibilityAllowed(true)
      }else setVisibilityAllowed(false)
      if(true){
       setEnabled(true)
      }else  setEnabled(true)     
    }
  } //end of mainwmc  
  mandWmc.setOutputMarkupId(true)
  mandWmc.setOutputMarkupPlaceholderTag(true)
  form.add(mandWmc)
  
  val blockedArtListwmc = new WebMarkupContainer("blockedArtListwmc") {
    override protected def onConfigure() = {
      if(true){
      setVisibilityAllowed(true)
      }else setVisibilityAllowed(false)
      if(true){
       setEnabled(true)
      }else  setEnabled(true)     
    }
  } //end of mainwmc  
  blockedArtListwmc.setOutputMarkupId(true)
  blockedArtListwmc.setOutputMarkupPlaceholderTag(true)
  form.add(blockedArtListwmc)

  val childWMC = new WebMarkupContainer("childWMC") {
    override protected def onConfigure() = {
      (mainPage.isMultipleDaysNR) match {
        case true  => setVisibilityAllowed(true)
        case false => setVisibilityAllowed(false)
      }
    }
  }
  childWMC.setOutputMarkupId(true)
  childWMC.setOutputMarkupPlaceholderTag(true)
  form.add(childWMC)
  
  var savedFilter = new DropDownChoice("savedFilter", VarModel(sqfEnt.savedFilter, sqfEnt.savedFilter_=), savedFilterList)
  savedFilter.setNullValid(true)
  savedFilter.setOutputMarkupId(true)
  form.add(savedFilter)

  /*var sl = new DropDownChoice("sl", VarModel(sqfEnt.sl, sqfEnt.sl_=), slList)
  sl.setOutputMarkupId(true)
  sl.setNullValid(false)
  f7FocusComp = sl
  form.add(sl)*/

  var purArea = new DropDownChoice("puar", VarModel(sqfEnt.puar, sqfEnt.puar_=), puarList.distinct)
  purArea.setOutputMarkupId(true)
  purArea.setNullValid(false)
  f7FocusComp = purArea
  form.add(purArea)

  var sid = new DropDownChoice("sid", VarModel(sqfEnt.sid, sqfEnt.sid_=), sidList)
  sid.setOutputMarkupId(true)
  sid.setNullValid(false)
  f7FocusComp = sid
  form.add(sid)

  /**
   * Setting the default value on load.
   */
  if (sqfEnt.dcList.isEmpty) {
    val defaultValue = ArrayBuffer[String]()
    if (sortDCDBList.size > 0) {
      defaultValue.append(sortDCDBList.get(0))
      sqfEnt.dcList_=(defaultValue)
    }
  }

  //val func = (selDCs: ArrayBuffer[String]) => { VarModel.forList(selDCs)}
  //val dcList = new ListMultipleChoice[String]("dcList", func(sqfEnt.dcList), sortDCDBList)
  /*
  * setting the selected values to the model 
  */
  // val dcList = new ListMultipleChoice("dcList", VarModel.forList1(sqfEnt.dcList, sqfEnt.dcList_=), sortDCDBList)
  val dcList = new ListMultipleChoice[String]("dcList", VarModel.forList(sqfEnt.dcList), sortDCDBList)
  dcList.setOutputMarkupId(true)
  dcList.setMaxRows(4)

  form.add(dcList)

  val merchGrp = new MSRichGenTextField("merchGrp", VarModel(sqfEnt.merGroupId, sqfEnt.merGroupId_=))
  merchGrp.setOutputMarkupId(true)
  form.add(merchGrp)

  val ordDay = new MSRichDateTextField("orderDay", VarModel(sqfEnt.ordDay, sqfEnt.ordDay_=))
  ordDay.setOutputMarkupId(true)
  form.add(ordDay)
  
  
  val futureOrderDay = new MSDropDownChoice("futureorderday", VarModel(sqfEnt.futureOrderDay,   sqfEnt.futureOrderDay_=), mainPage.futureAvlOrdDates.toList)
  futureOrderDay.setOutputMarkupId(true)
  futureOrderDay.setNullValid(true)
  childWMC.add(futureOrderDay)

  val sgNo = new MSRichGenTextField("sgNr", VarModel(sqfEnt.sgNr, sqfEnt.sgNr_=))
  sgNo.setOutputMarkupId(true)
  form.add(sgNo)

  val artNo = new MSRichGenTextField("artNr", VarModel(sqfEnt.artNr, sqfEnt.artNr_=))
  artNo.setOutputMarkupId(true)
  form.add(artNo)

  val subSysNo = new MSRichGenTextField("subsysNr", VarModel(sqfEnt.subSysNr, sqfEnt.subSysNr_=))
  subSysNo.setOutputMarkupId(true)
  form.add(subSysNo)

  val artDesc = new MSRichGenTextField("artDesc", VarModel(sqfEnt.artDesc, sqfEnt.artDesc_=))
  artDesc.setOutputMarkupId(true)
  form.add(artDesc)
    
  val artListSettings = (MSCompSettings(() => RootApp.isBlockArtReq, () => true))
  
  var articleList = MSDropDownChoice("artList", VarModel(sqfEnt.articleList, sqfEnt.articleList_=), artList.toList)(artListSettings)
  articleList.setOutputMarkupId(true)
  mainwmc.add(articleList)

  
  articleList.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      
    }
  })
  
  val mandArtSettings = (MSCompSettings(() => true, () => isAsstCode))
  
  var mandArticles = MSDropDownChoice("mandArtList", VarModel(sqfEnt.mandArticles, sqfEnt.mandArticles_=), mandArtList.toList)(mandArtSettings)
  mandArticles.setOutputMarkupId(true)
  mandWmc.add(mandArticles)

  mandArticles.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      
    }
  })
  
   val blockedArtSettings = (MSCompSettings(() => true, () => true))
  
  var blockedArtList = MSDropDownChoice("blockedArtList", VarModel(sqfEnt.blockArtList, sqfEnt.blockArtList_=), blockedList.toList)(blockedArtSettings)
  blockedArtList.setOutputMarkupId(true)
  blockedArtListwmc.add(blockedArtList)

  blockedArtList.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      
    }
  })
 
  
  var flowType = new DropDownChoice("flowType", VarModel(sqfEnt.flowType, sqfEnt.flowType_=), flowTypeList)
  flowType.setOutputMarkupId(true)
  form.add(flowType)

  val commSupp = new MSRichGenTextField("commSupp", VarModel(sqfEnt.commSupp, sqfEnt.commSupp_=))
  commSupp.setOutputMarkupId(true)
  form.add(commSupp)

  var promo = new DropDownChoice("promo", VarModel(sqfEnt.promo, sqfEnt.promo_=), promoList)
  promo.setOutputMarkupId(true)
  form.add(promo)
  

  var cutOffTimes = new DropDownChoice("cut", VarModel(sqfEnt.cot, sqfEnt.cot_=), assortmentCutoffListWithStatus)
  // var cutOffTimes = new DropDownChoice("cut",assortmentchoices) 
  cutOffTimes.setNullValid(true)
  cutOffTimes.setOutputMarkupId(true)
  f7FocusComp = cutOffTimes

  //  UFM-146: To select a dedicated COT in SQS filter to improve the quality of ordering
  val ajaxFunctSetButton = (target: AjaxRequestTarget) => {}

  val cutoffRadioButtonGroup = MSAjaxRadioGroup("group", VarModel(sqfEnt.isExactcot, sqfEnt.isExactcot_=), { (target: AjaxRequestTarget) => {} }, form);

  val cutuntilRadio = MSAjaxRadioButton("cutuntil", VarModel(false), ajaxFunctSetButton, cutoffRadioButtonGroup)
  val exactRadio = MSAjaxRadioButton("exact", VarModel(true), ajaxFunctSetButton, cutoffRadioButtonGroup)

  cutoffRadioButtonGroup.setRenderBodyOnly(false)
  cutoffRadioButtonGroup.setOutputMarkupId(true)  
  
  val isOrdMSCSettings = (MSCompSettings(() => true, () => isOrdExp))
   val isOrd = MSCheckBox("isOrd", VarModel(sqfEnt.isOrd, sqfEnt.isOrd_=), form)(isOrdMSCSettings)

  form.add(cutOffTimes)
  
   /**
   *  On change event on futureOrderDay filed
   */
  futureOrderDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      (sqfEnt.futureOrderDay == null) match {
        case true  => sqfEnt.ordDay = new Date(System.currentTimeMillis()) //Current Date
        case false => sqfEnt.ordDay = dateFormat.parse(sqfEnt.futureOrderDay)
      }
      target.add(ordDay)
    }
  })

  /**
   *  On change event on dcList filed
   */
  dcList.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      //sqfEnt.dcList.clear()
      sqfEnt.dcList_=(dcList.getModel().getObject)
    }
  })

  onChangeForSavedFilter
  /**
   *  On change event on SavedFilter filed
   */

  def onChangeForSavedFilter() = {

    savedFilter.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      override def onUpdate(target: AjaxRequestTarget) {

        (sqfEnt.savedFilter != null && !sqfEnt.savedFilter.isEmpty()) match {

          case true => {
            if (rootSession.userPrefFilterEntity != null && rootSession.userPrefFilterEntity.sqFilterMap.size > 0
              && rootSession.userPrefFilterEntity.sqFilterMap.contains(sqfEnt.savedFilter)) {
              val userSavedFilterMap = rootSession.userPrefFilterEntity.sqFilterMap
              val selectedFilterEnty = userSavedFilterMap.get(sqfEnt.savedFilter)
              sqfEnt.savedFilter_=(selectedFilterEnty.savedFilter)
              sqfEnt.sl_=(selectedFilterEnty.sl)
              sqfEnt.puar_=(selectedFilterEnty.puar)
              sqfEnt.sid_=(selectedFilterEnty.sid)
              sqfEnt.dcList.clear()
              sqfEnt.dcList_=(selectedFilterEnty.dcList)
              val modelObject = dcList.getModel()
              modelObject.setObject(sqfEnt.dcList)
              dcList.setModel(modelObject)
              //sqfEnt.ordDay_=(selectedFilterEnty.ordDay)
              sqfEnt.sgNr_=(selectedFilterEnty.sgNr)
              sqfEnt.artNr_=(selectedFilterEnty.artNr)
              sqfEnt.artDesc_=(selectedFilterEnty.artDesc)
              sqfEnt.subSysNr_=(selectedFilterEnty.subSysNr)
              sqfEnt.merGroupId_=(selectedFilterEnty.merGroupId)
              sqfEnt.articleList_=(selectedFilterEnty.articleList)
              sqfEnt.mandArticles_=(selectedFilterEnty.mandArticles)
              sqfEnt.blockArtList_=(selectedFilterEnty.blockArtList)
              sqfEnt.flowType_=(selectedFilterEnty.flowType)
              sqfEnt.commSupp_=(selectedFilterEnty.commSupp)
              sqfEnt.promo_=(selectedFilterEnty.promo)
              sqfEnt.cot_=(selectedFilterEnty.cot)
              buildFreshCutOffList(selectedFilterEnty.puar,selectedFilterEnty.sid)
              sqfEnt.isExactcot = (selectedFilterEnty.isExactcot)
              sqfEnt.isOrd_=(selectedFilterEnty.isOrd)
			        //sqfEnt.futureOrderDay_=(selectedFilterEnty.futureOrderDay)
            }

          }
          case false => {
            sqfEnt.sgNr_=("")
            sqfEnt.artNr_=("")
            sqfEnt.artDesc_=("")
            sqfEnt.subSysNr_=("")
            sqfEnt.merGroupId_=("")
            sqfEnt.articleList_=("")
            sqfEnt.mandArticles_=("")
            sqfEnt.blockArtList_=("")
            sqfEnt.flowType_=("")
            sqfEnt.commSupp_=("")
            sqfEnt.promo_=("")
            sqfEnt.cot_=("")
            sqfEnt.isExactcot=false
            sqfEnt.isOrd=false
            sqfEnt.futureOrderDay_=("")
          }
        }

        target.add(savedFilter)
        //target.add(sl)
        target.add(purArea)
        target.add(sid)
        target.add(dcList)
        target.add(ordDay)
        target.add(sgNo)
        target.add(artNo)
        target.add(artDesc)
        target.add(subSysNo)
        target.add(merchGrp)
        target.add(articleList)
        target.add(mandArticles)
        target.add(blockedArtList)
        target.add(flowType)
        target.add(commSupp)
        target.add(promo)
        target.add(cutOffTimes)
        target.add(cutuntilRadio)
        target.add(exactRadio)
        target.add(isOrd)
        target.add(futureOrderDay)
      }
    })
  }

  /**
   *  On change event on purchase area filed
   */
  purArea.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      var tmp:String=""
      if(sqfEnt.sid=="")tmp=sidList(0)else tmp=sqfEnt.sid
      buildFreshCutOffList(sqfEnt.puar,tmp)
      target.add(cutOffTimes)
      target.add(mandArticles)
    }
  })

  /**
   *  On change event on store-id filed
   */
  sid.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      buildFreshCutOffList(sqfEnt.puar,sqfEnt.sid)
      target.add(cutOffTimes)
    }
  })

  /**
   * To check whether the given filter criteria is valid or not.
   */
  def isValidFilterCriteria(target: AjaxRequestTarget): Boolean = {
    var sbRes = new StringBuffer()
    /*QC 22208 : F7/F8 issue handled*/
    if (sqfEnt.sid == null || sqfEnt.sid.equalsIgnoreCase("")) {
      if (sidList.size > 0) sqfEnt.sid_=(sidList.get(0))
      else sqfEnt.sid_=("0")
    }
    
    /* Check for puar valid input */
    sbRes = validate.isValidPuarCriteria(sqfEnt)
    if (sbRes != null) { mainPage.showErrorMsg(sbRes.toString(), target); return false }
    
    /* Check for sgno, artno and subsysno valid input */
    sbRes = validate.isValidAdlFilterCriteria(sqfEnt)
    if (sbRes.length > 0) { mainPage.showErrorMsg(sbRes.toString(), target); return false }

    /* Check the Delivery Day Until  search is valid or not */
    sbRes = validate.isValidOrdDay(sqfEnt)
    if (sbRes.length > 0) { mainPage.showErrorMsg(sbRes.toString(), target); return false }

    if (sbRes.length == 0) return true else false
  } //end of doValidate

  var isFromOK = false

  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      if(!sidList.isEmpty()){
      if (mainPage.blnFilterSubmit && isValidFilterCriteria(target)) {
        mainPage.blnFilterSubmit = false
        isFromOK = true
        onExecute(target)
            } else if(isValidFilterCriteria(target)){
        isFromOK = true
        onExecute(target)
       }
      }else mainPage.showErrorMsg("Login user don't have assigned stores ", target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})

  form.add(okSubmitLink)

  /** Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  form.add(lnk)

  //

  val webmarkup = new WebMarkupContainer("savebtnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)

    }
  } //end of btnwmc  
  webmarkup.setOutputMarkupId(true)
  webmarkup.setOutputMarkupPlaceholderTag(true)
  form.add(webmarkup)

  var modals = new ModalWindow("modals")
  modals.setInitialHeight(800)
  modals.setInitialWidth(800)
  form.add(modals)

  webmarkup.add(MSAjaxLink("saveFilterCreteria",
    (target: AjaxRequestTarget) => {
      showSaveFilterModal(target, modals, sqfEnt)
    }, (target: AjaxRequestTarget) => {
      onAbort(target)
    }, webmarkup, toolTip = mainPage.getKeyVal("savedFilterChanges"))(MSCompSettings(() => true, () => true)))

  def showSaveFilterModal(target: AjaxRequestTarget, modal: ModalWindow, sqsEntity: StoreQtySelectedFilterEntity) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val modalpanel = new StoreQtySaveFilterPanel(modal.getContentId, modal, sqsEntity, mainPage, this)
    modal.setContent(modalpanel)
    modal.setTitle("Filter Saving:")
    modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    modal.setAutoSize(true)
    modal.show(target)
  } //end of showPromotionModal

  ///////////////////////////////////////////////
  /*  var save = MSAjaxLink("save", 
    (target: AjaxRequestTarget) => {
      openModal(modalpanel, target)
    },
    (target: AjaxRequestTarget) => {
     log.error("error on call modallink8")
    })

  form.add(save)*/
  val wmc = new WebMarkupContainer("delbtnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)

    }
  } //end of btnwmc  
  wmc.setOutputMarkupId(true)
  wmc.setOutputMarkupPlaceholderTag(true)
  form.add(wmc)

  //remove button  
  val lnk1 = MSAjaxLink("removeSavedFilter",
    (target: AjaxRequestTarget) => {
      // onAbort(target)
      (rootSession.userPrefFilterEntity != null && rootSession.userPrefFilterEntity.sqFilterMap.containsKey(sqfEnt.savedFilter)) match {
        case true => {
          rootSession.userPrefFilterEntity.sqFilterMap.remove(sqfEnt.savedFilter)
          rootSession.removeUserFilterPreferencesInDB()
          savedFilterList.clear()
          savedFilterList ++= (rootSession.userPrefFilterEntity.sqFilterMap.keySet().toList.sortBy { ele => ele.toLowerCase() })
          sqfEnt.savedFilter_=("")
          target.add(savedFilter)
          mainPage.showInfoMsg(mainPage.getKeyVal("SaveFilterRemoved"), target)
        }
        case false => //nothing to do
      }

    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    }, wmc, toolTip = mainPage.getKeyVal("removeFilterChanges"))(MSCompSettings(() => true, () => true))
  wmc.add(lnk1)

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onkeyup");

  /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onchange");

  /**
   *  Get the assortment for the selected puar
   */
  def buildFreshMap(filterDataList: List[AssortmentEntity]) = {
    assrtNameList.clear()
    for (le <- filterDataList.sortBy(_.projektID)) {
      assrtNameList += le.assrtName
    } //end of for loop     
  } //end of buildFreshMap

  /**
   * To set the initial values, if any while showing the dialog.
   */
  def setInitialValues(): Unit = {
    mainPage.blnFilterSubmit = true
  } //end of setInitialValues

  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    if (isFromOK)
      doOnExecute(target)
    else if (mainPage.blnFilterSubmit && isValidFilterCriteria(target)) {
      mainPage.blnFilterSubmit = false
      doOnExecute(target)
        } else if(isValidFilterCriteria(target)){
      doOnExecute(target)
    }
    isFromOK = false
  } //end of onExecute

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    // if F8 shall be limited to execute only when modal is shown ...    
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      var assName = ""
      try {

        var submitParameters: PageParameters = new PageParameters
        if (sqfEnt.dcList.size() > 0) {
          sqfEnt.dcNr = sqfEnt.dcList.mkString(",")
          submitParameters.set("paramDC", sqfEnt.dcNr)
        } else submitParameters.set("paramDC", dcDBList.mkString(","))

        if (sqfEnt.dcList.size() > 0) {
          submitParameters.set("paramDcList", sqfEnt.dcList.mkString(","))
        } else submitParameters.set("paramDcList", "")

        submitParameters.set("paramPUAR", sqfEnt.puar.toInt)

        if (sqfEnt.sl != null && !(sqfEnt.sl.equals("")))
          submitParameters.set("paramSL", sqfEnt.sl)
        else submitParameters.set("paramSL", "")

        if (sqfEnt.sid != null && !(sqfEnt.sid.equals("")))
          submitParameters.set("paramSID", sqfEnt.sid)
        else submitParameters.set("paramSID", "")
                 
        if (sqfEnt.isExactcot==true){
          submitParameters.set("paramECOT", sqfEnt.isExactcot)
         }
           if (sqfEnt.cot != null && !(sqfEnt.cot.equals("")))
            submitParameters.set("paramCOT", sqfEnt.cot)
          else {
            if (assortmentCutoffList != null && !(assortmentCutoffList.isEmpty))
              submitParameters.set("paramCOT", assortmentCutoffList.max)
            else
              submitParameters.set("paramCOT", "")
          }
       
        if (ordDay.getModelObject() == null) submitParameters.set("paramOrdDay", "")
        else submitParameters.set("paramOrdDay", dateFormat format (sqfEnt.ordDay))

        /*
        * set day of the week
        */

        /* Additional filter criteria */
        submitParameters.set("paramSgNr", sqfEnt.sgNr)
        submitParameters.set("paramArtNr", sqfEnt.artNr)
        submitParameters.set("paramSubsysNr", sqfEnt.subSysNr)
        submitParameters.set("paramArtDesc", sqfEnt.artDesc)
        submitParameters.set("paramMerchGrp", sqfEnt.merGroupId)
        submitParameters.set("paramsSavedFilter", sqfEnt.savedFilter)
        submitParameters.set("paramFlowType", sqfEnt.flowType)
        submitParameters.set("paramArticlelist", sqfEnt.articleList)
        submitParameters.set("paramMandArticles", sqfEnt.mandArticles) 
        submitParameters.set("paramBlockedArticles", sqfEnt.blockArtList)
        submitParameters.set("paramCommSupp", sqfEnt.commSupp)
        submitParameters.set("paramPromo", sqfEnt.promo)
        submitParameters.set("paramIsOrd", sqfEnt.isOrd)
        submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
        submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
        submitParameters.set("futureOrdDay", sqfEnt.futureOrderDay)
        /* To differentiate whether it is from main screen or from filter */
        submitParameters.set("isFromfilter", "true")
        log.info("submitparameter SAFP: " + submitParameters)
        /* In order to address the QC:17076,22333,24706 - Disable modal window to prevent multiple clicks*/
        // setResponsePage(classOf[StoreQtyScreen], submitParameters)  
        mainPage.yellowPanel.isModalEnabled = false
        target.add(mainPage.getYellowPanel.modalpanel)
        val url = urlFor(classOf[StoreQtyScreen], submitParameters)
        target.appendJavaScript("window.location='" + url + "';")

      } catch {
        case e: Throwable => log.error("Unable to set the selected values in filter:" + e.printStackTrace())
      }
    } else {
      log.debug("called F8, but no modal.shown ...")
    }
  }

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  }
} // end of StockOrderCorrFilterPanel  class 
