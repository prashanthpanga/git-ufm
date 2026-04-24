package net.metrosystems.ufm.ordermaintenance

import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.asScalaSet
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.JavaConversions.mapAsScalaMap
import scala.collection.JavaConversions.seqAsJavaList
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.validation.validator.PatternValidator
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.DateUtil.getNextDayDate
import net.metrosystems.base.util.DateUtil.today
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootAppConstants.ART_ORD
import net.metrosystems.base.web.RootAppConstants.BBXD_TYP_UI
import net.metrosystems.base.web.RootAppConstants.ONLY_ART
import net.metrosystems.base.web.RootAppConstants.ONLY_ORD
import net.metrosystems.base.web.RootAppConstants.RUSH_TYP_UI
import net.metrosystems.base.web.RootAppConstants.SELF_SERVICE_STOCK_ORDER_AND_STOC_DIST_UI
import net.metrosystems.base.web.RootAppConstants.SELF_SERVICE_STOCK_ORDER_UI
import net.metrosystems.base.web.RootAppConstants.STOC_DIST_TYP_UI
import net.metrosystems.base.web.RootAppConstants.STOC_TYP_UI
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.checkbox.MSAjaxCheckBox
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSAjaxSettings.convert
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.ordermaintenance.comp.OMFilterSavePanel
import net.metrosystems.ufm.ordermaintenance.comp.OMStoreSearch
import net.metrosystems.ufm.ordermaintenance.comp.OMSuppSearchPanel
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.ufm.ordermaintenance.entity.OMUtilGlue
import net.metrosystems.ufm.ordermaintenance.xdock.comp.OMXDDCDeldayHolidayPanel
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDDCDeldayHolidayEntity
import net.metrosystems.ufm.suppliercommunication.entity.common.SCCommonUtil
import net.metrosystems.ufm.ordermaintenance.comp.OMDeldayValidationPanel
import net.metrosystems.ufm.ordermaintenance.entity.OMDeldayValidationEntity
import net.metrosystems.ufm.stockorder.entity.StkOrdSelectedFilterEntity
import scala.collection.mutable.ArrayBuffer
import org.apache.wicket.markup.html.form.ListMultipleChoice
import net.metrosystems.base.web.component.mulitiselect.MultiSelectPanel
import net.metrosystems.base.web.component.mulitiselect.MultiSelectPanel
import net.metrosystems.base.web.component.ListMultipleChoice.MSListMultipleChoice


/**
 * A panel component which holds the OMFilter information.
 */
class OMFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: OMScreen) extends MSFilterPanel(id, modal) {

  val validate = new OMValidation(ms)
  val dateFormat = ms.rootSession.dateFormat
  val oneDay = 1
  val tomorrow = getNextDayDate()
  val mainpage=ms
  lazy val actualParamConfig = SCCommonUtil.getSteeringAndOrdRptsParams()
  val realholidays=RootApp.holidayList
  var dcSatSunHoliMap = new HashMap[Int,(Int,Int,Int)]
  var bcflag=false

  var delDay = ListBuffer[Date]()
  /* HashMaps are maintained to track the selected values */
  val assrtNameList = ListBuffer[String]()
  val puarList      = ListBuffer[Int]()
  val ordTypeLi     = ListBuffer[String]()
  ordTypeLi.append(STOC_TYP_UI)
  ordTypeLi.append(STOC_DIST_TYP_UI)
  ordTypeLi.append(RUSH_TYP_UI)
  ordTypeLi.append(BBXD_TYP_UI)
  val orderViewLi = List(STOC_DIST_TYP_UI, SELF_SERVICE_STOCK_ORDER_UI, SELF_SERVICE_STOCK_ORDER_AND_STOC_DIST_UI)
  val artSelectList = List(ART_ORD, ONLY_ORD, ONLY_ART)
  val orderNoMand = ms.getKeyVal("omsdOrdernoMand")
  var vStIdLbl = "several"
  var savedFilterList = new ListBuffer[String]
  val rootSession = getSession().asInstanceOf[RootSession]
  
  /* Prepare the DC list by fetching the existing DCs and sort it */
  var dcDBList = ms.dcDBList.sorted
  
  if(!dcDBList.isEmpty){
  dcSatSunHoliMap =RootApp.dcHolidayFlagMap(dcDBList.mkString(","))
  
  }
   val sortDCDBList =dcDBList.to[ListBuffer]
  val prmBC = inputParams.get("paramBC").toString()
  val bcList = ListBuffer("0","2") 
  
  /* Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.assrtLi
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /* Prepare the PUAR List */
//  assrtdbList.map(a => puarList.append(a.puar) )
  
    /** PUAR List preparation with respect to user role access */
  setPuarList()
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("mainmenu_order_maintenance").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
    val puars = ms.screenPuarList.get("mainmenu_order_maintenance") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_order_maintenance").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }
    puars.foreach { ele => puarList += ele.toInt }
  }

  def getOMfiltGlue = new OMUtilGlue()
  /* Get the list of saved Filters w.r.t user */
  if (rootSession.userPrefFilterEntity != null && rootSession.userPrefFilterEntity.omFilterMap.size > 0)
    savedFilterList ++= (rootSession.userPrefFilterEntity.omFilterMap.keySet().toList.sortBy { ele => ele.toLowerCase() })


  /* Get the page parameters */
  var paramsSavedFilter = inputParams.get("paramsSavedFilter").toString()
  var prmPuar = inputParams.get("paramPUAR").toString()
  var prmAssortment = inputParams.get("paramAssortment").toString()
  var prmOrderType = inputParams.get("paramOrderType").toString()
  var prmDc = inputParams.get("paramDc").toString()
  
  var pOrderDay = inputParams.get("paramOrderDay").toString()
  var pDelDayFrom = inputParams.get("paramDelDayFrom").toString()
  var pDelDayUntil = inputParams.get("paramDelDayUntil").toString()
  var prmOrderDay = if(pOrderDay != null && !pOrderDay.equals("")) dateFormat.parse(pOrderDay) else null
  var prmDelDayFrom   = if(pDelDayFrom != null && !pDelDayFrom.equals("")) dateFormat.parse(pDelDayFrom) else null
  var prmDelDayUntil   = if(pDelDayUntil != null && !pDelDayUntil.equals("")) dateFormat.parse(pDelDayUntil) else null
  
  var pOrdNos    = (inputParams.get("paramOrdNos").isNull()) match { case true => ""; case false => inputParams.get("paramOrdNos").toString() }     
  var pSuppNos   = (inputParams.get("paramSuppNos").isNull()) match { case true => ""; case false =>  inputParams.get("paramSuppNos").toString() }
  var pSuppName  = (inputParams.get("paramSuppName").isNull()) match { case true => ""; case false =>  inputParams.get("paramSuppName").toString() }
  
  var pSupNo     = (inputParams.get("paramSupNo").isNull()) match { case true => ""; case false =>  inputParams.get("paramSupNo").toString() }
  var pSupName   = (inputParams.get("paramSupName").isNull()) match { case true => ""; case false =>  inputParams.get("paramSupName").toString() }   
  
  var pArtNos    = (inputParams.get("paramArtNos").isNull()) match { case true => ""; case false =>  inputParams.get("paramArtNos").toString() }    
  
  var pSgNr      = (inputParams.get("paramSgNr").isNull()) match { case true => ""; case false =>  inputParams.get("paramSgNr").toString() }        
  var pSubSysNr  = (inputParams.get("paramSubSysNr").isNull()) match { case true => ""; case false =>  inputParams.get("paramSubSysNr").toString() }
  var pArDesc    = (inputParams.get("paramArtDesc").isNull()) match { case true => ""; case false =>  inputParams.get("paramArtDesc").toString() }  
  var paramMerchGrp    = (inputParams.get("paramMerchGrp").isNull()) match { case true => ""; case false =>  inputParams.get("paramMerchGrp").toString() }  
  val listvalsAsString = inputParams.get("paramDcList").toString()
  
  var selectedVals = ArrayBuffer[String]()
  
  if (listvalsAsString != null && listvalsAsString.length() > 0) {
    selectedVals.clear()
    listvalsAsString.split(",").foreach((s: String) => selectedVals.add(s.trim))
  } else {
    selectedVals.clear()
  }

  var pSelStNos  = {
    var selStNos = inputParams.get("paramSelStNos").toString()
    if(selStNos == null || selStNos.isEmpty()) selStNos = ms.allStores.map(_.id.toString()).toList.mkString(",")
    selStNos
  }
  var pOrderView     = (inputParams.get("paramOrderView").isNull()) match { case true => ""; case false =>  inputParams.get("paramOrderView").toString() }
  var isNewDist   = inputParams.get("paramIsNewDist")
  var isNotifiedOrders = inputParams.get("paramIsNotifiedStocOrds")
  vStIdLbl        = inputParams.get("paramStIdLbl").toString()
  var isrecievedOrders   = inputParams.get("paramisrecievedOrders")
  var pArtSelect     = (inputParams.get("paramArtSelect").isNull()) match { case true => ""; case false =>  inputParams.get("paramArtSelect").toString() }
  var isPreferredSt=inputParams.get("paramisPreferredSt")
   val isFromFilter = inputParams.get("isFromfilter").toString
   val paramDistKey = inputParams.get("paramDistributionKey")
  var filterEnty = OMFilterEntity(prmPuar.toInt, prmAssortment, "", prmDc, prmOrderDay, prmDelDayFrom,prmDelDayUntil, pOrdNos,pSuppNos,pSuppName,pArtNos,pSgNr,pSubSysNr,pArDesc,paramMerchGrp)
  filterEnty.disOrdTyp_=(prmOrderType); if(!isNewDist.isNull() && !isNewDist.isEmpty()) filterEnty.isNewDist_=(isNewDist.toBoolean())
  if(!isNotifiedOrders.isNull() && !isNotifiedOrders.isEmpty()) filterEnty.isNotifiedOrders_=(isNotifiedOrders.toBoolean())
  filterEnty.supNo_=(pSupNo); filterEnty.supName_=(pSupName)
  filterEnty.orderView_=(pOrderView)
  filterEnty.savedFilter = (paramsSavedFilter)
  filterEnty.prmBC_= (prmBC)
  filterEnty.dcNos_=(selectedVals)
  val (isDistEnable, isFromForm) = if(isFromFilter=="true")(paramDistKey.toBoolean(), true) else ((if(filterEnty.isNewDist)RootApp.considerDistributionKey(prmPuar.toInt) else false), false)
  filterEnty.setDistributionKey_=(isDistEnable)
  isEnable_=(isDistEnable)
  def bcBool=(filterEnty.isStocDistType&&filterEnty.isNewDist || (filterEnty.isRushType && filterEnty.isNewDist))
  
 if(!isPreferredSt.isNull() && !isPreferredSt.isEmpty()) filterEnty.isPreferredSt_=(isPreferredSt.toBoolean())  
 if(!isrecievedOrders.isNull() && !isrecievedOrders.isEmpty()) filterEnty.isrecievedOrders_=(isrecievedOrders.toBoolean())
  
 if(pSelStNos != null && !(pSelStNos.trim().equals(""))) filterEnty.selStIdLi.appendAll((pSelStNos.split(",")).toList)
  filterEnty.artSelect=(pArtSelect)
  if(filterEnty.selStId!=null && !filterEnty.selStId.equalsIgnoreCase("")) doSetSelSts( (filterEnty.selStId.split(",")).toList)
  else doSetSelSts(filterEnty.selStIdLi.toList)
  var coniderGre=RootApp.considerOnlyGRE(filterEnty.puar)
  
 /*
  * Refreshing the assortment list based on the puar value.
  */
  val assortList = assrtdbList.filter(elePuar => elePuar.puar == prmPuar.toInt)
  if (assortList.size > 0) buildFreshMap(assortList)

 /**
  * Create Form component and all other components
  * to the form
  */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)
   
  var modals = new MSModalWindow("modals")
 modals.setOutputMarkupId(true)
 modals.setOutputMarkupPlaceholderTag(true)
  form.add(modals)
  
  val typDcDateWmc = new WebMarkupContainer("typDcDateWmc") 
  typDcDateWmc.setOutputMarkupId(true)
  typDcDateWmc.setOutputMarkupPlaceholderTag(true)
  form.add(typDcDateWmc)
  
  val ordTyeWmc = new WebMarkupContainer("ordTyeWmc") 
  ordTyeWmc.setOutputMarkupId(true)
  ordTyeWmc.setOutputMarkupPlaceholderTag(true)
  typDcDateWmc.add(ordTyeWmc)
  
  val orderViewWmc = MSWebMarkupContainer("orderViewWmc") (MSCompSettings(() => (filterEnty.isStocDistType && !filterEnty.isNewDist))) 
  orderViewWmc.setOutputMarkupId(true)
  orderViewWmc.setOutputMarkupPlaceholderTag(true)
  typDcDateWmc.add(orderViewWmc)
  
  val artCheckview = MSWebMarkupContainer("artCheckview") (MSCompSettings(() => (filterEnty.isStocDistType && filterEnty.isNewDist))) 
  artCheckview.setOutputMarkupId(true)
  artCheckview.setOutputMarkupPlaceholderTag(true)
  typDcDateWmc.add(artCheckview)
  
  val artSelectWmc = MSWebMarkupContainer("artSelectWmc") (MSCompSettings(() => (filterEnty.isStocDistType && filterEnty.isNewDist))) 
  artSelectWmc.setOutputMarkupId(true)
  artSelectWmc.setOutputMarkupPlaceholderTag(true)
  typDcDateWmc.add(artSelectWmc)
  
  val stIdCompWmc = MSWebMarkupContainer("stIdCompWmc") (MSCompSettings(() => filterEnty.isStSearchRequired, () => true))  
  stIdCompWmc.setOutputMarkupId(true)
  stIdCompWmc.setOutputMarkupPlaceholderTag(true)
  form.add(stIdCompWmc)
 
  val isPreferred = MSWebMarkupContainer("isPreferred") (MSCompSettings(() => ((filterEnty.isStocDistType || filterEnty.isRushNew) && filterEnty.isNewDist))) 
  isPreferred.setOutputMarkupId(true)
  isPreferred.setOutputMarkupPlaceholderTag(true)
  stIdCompWmc.add(isPreferred)
  
  val isDistributionKey = MSWebMarkupContainer("isDistributionKey")(MSCompSettings(() => ((filterEnty.isStocDistType || filterEnty.isRushNew) && filterEnty.isNewDist), () => isEnable))
  isDistributionKey.setOutputMarkupId(true)
  isDistributionKey.setOutputMarkupPlaceholderTag(true)
  stIdCompWmc.add(isDistributionKey)

  var showStoreView = false
  val stViewCompWmc = MSWebMarkupContainer("stViewCompWmc") (MSCompSettings(() => (filterEnty.isStSearchRequired && showStoreView), () => true))
  stViewCompWmc.setOutputMarkupId(true)
  stViewCompWmc.setOutputMarkupPlaceholderTag(true)
  form.add(stViewCompWmc)
  
  var showSuppView = filterEnty.isNewDist
  val suppViewCompWmc = MSWebMarkupContainer("suppViewCompWmc") (MSCompSettings(() => (filterEnty.isSuppSearchRequired && showSuppView), () => true))
  suppViewCompWmc.setOutputMarkupId(true)
  suppViewCompWmc.setOutputMarkupPlaceholderTag(true)
  form.add(suppViewCompWmc)
  
  //var showSuppView = filterEnty.isNewDist
  val addlCriteriaWmc = new WebMarkupContainer("addlCriteriaWmc") 
  addlCriteriaWmc.setOutputMarkupId(true)
  //addlCriteriaWmc.setOutputMarkupPlaceholderTag(true)
  form.add(addlCriteriaWmc)
  
  var savedFilter = new DropDownChoice("savedFilter", VarModel(filterEnty.savedFilter, filterEnty.savedFilter_=), savedFilterList)
  savedFilter.setNullValid(true)
  savedFilter.setOutputMarkupId(true)
  form.add(savedFilter)
  
  onChangeForSavedFilter
  /**
   *  On change event on SavedFilter filed
   */

  def onChangeForSavedFilter() = {

    savedFilter.add(new AjaxFormComponentUpdatingBehavior("onchange") {
      override def onUpdate(target: AjaxRequestTarget) {

        (filterEnty.savedFilter != null && !filterEnty.savedFilter.isEmpty()) match {

          case true => {
            if (rootSession.userPrefFilterEntity != null && rootSession.userPrefFilterEntity.omFilterMap.size > 0
              && rootSession.userPrefFilterEntity.omFilterMap.contains(filterEnty.savedFilter)) {
              val userSavedOMFilterMap = rootSession.userPrefFilterEntity.omFilterMap
              val selectedOmFilterEnty = userSavedOMFilterMap.get(filterEnty.savedFilter)
              filterEnty.savedFilter_=(selectedOmFilterEnty.savedFilter)
              filterEnty.puar_=(selectedOmFilterEnty.puar)
              filterEnty.assortment_=(selectedOmFilterEnty.assortment)
              filterEnty.disOrdTyp_=(selectedOmFilterEnty.disOrdTyp)
              filterEnty.dcNo_=(selectedOmFilterEnty.dcNo)
              filterEnty.dcNos.clear()
              filterEnty.dcNos_=(selectedOmFilterEnty.dcNos)
              val modelObject=multiDc.getModel()
              modelObject.setObject(filterEnty.dcNos)
              multiDc.setModel(modelObject)
              //filterEnty.ordDay_=(selectedOmFilterEnty.ordDay)
              //filterEnty.delDayFrom_=(selectedOmFilterEnty.delDayFrom)
              //filterEnty.delDayUntil_=(selectedOmFilterEnty.delDayFrom)
              filterEnty.ordNos_=(selectedOmFilterEnty.ordNos)
              filterEnty.supName_=(selectedOmFilterEnty.supName)
              filterEnty.supNo_=(selectedOmFilterEnty.supNo)
              filterEnty.suppName = (selectedOmFilterEnty.suppName)
              filterEnty.suppNos = (selectedOmFilterEnty.suppNos)
              filterEnty.sgNr = (selectedOmFilterEnty.sgNr)
              filterEnty.subSysNr_=(selectedOmFilterEnty.subSysNr)
              filterEnty.artNos = (selectedOmFilterEnty.artNos)
              filterEnty.artDesc = (selectedOmFilterEnty.artDesc)
              filterEnty.merGroupId = (selectedOmFilterEnty.merGroupId)
              filterEnty.isNewDist = (selectedOmFilterEnty.isNewDist)
              filterEnty.isNotifiedOrders = (selectedOmFilterEnty.isNotifiedOrders)
              filterEnty.selStId = (selectedOmFilterEnty.selStId)
              filterEnty.prmBC_=(selectedOmFilterEnty.prmBC)
              if (filterEnty.isRushNew && filterEnty.supNo != null && !filterEnty.supNo.isEmpty()) {
                ms.isOrderSchemaBtnEnable = selectedOmFilterEnty.isOrderSchemaBtnEnable
                if (ms.isOrderSchemaBtnEnable) {
                  ms.isOrderSchemaBtnDis = selectedOmFilterEnty.isOrderSchemaBtnDis
                } else {
                  ms.isOrderSchemaBtnDis = true
                }
                /* ms.isOrderSchemaBtnValDis = selectedOmFilterEnty.isOrderSchemaBtnValDis
                ms.isOrderSchemaBtnValEnable = selectedOmFilterEnty.isOrderSchemaBtnValEnable*/
                ms.isOrderSchemaBtnValDis = false
                ms.isOrderSchemaBtnValEnable = false

              }
              if (selectedOmFilterEnty.selStId != null && !selectedOmFilterEnty.selStId.equalsIgnoreCase("")) {
                filterEnty.selStIdLi.clear()
                filterEnty.selStIdLi.appendAll(selectedOmFilterEnty.selStId.split(",").toList)
              } else filterEnty.selStIdLi.appendAll(ms.allStores.map(_.id.toString()).toList)

              filterEnty.isPreferredSt = (selectedOmFilterEnty.isPreferredSt)
              filterEnty.isrecievedOrders = (selectedOmFilterEnty.isrecievedOrders)
              if (filterEnty.isNewDist) filterEnty.artSelect = selectedOmFilterEnty.artSelect
              bcflag = (filterEnty.isStocDistType && filterEnty.isNewDist || (filterEnty.isRushType && filterEnty.isNewDist))

            }
          }
          case false => {
            filterEnty.disOrdTyp_=(STOC_TYP_UI)
            if (puarList != null && !puarList.isEmpty) filterEnty.puar_=(puarList.get(0))
            val assortList = assrtdbList.filter(elePuar => elePuar.puar == filterEnty.puar)
            if (assortList != null && !assortList.isEmpty) filterEnty.assortment_=(assortList.get(0).assrtName)

            filterEnty.supName_=("")
            filterEnty.supNo_=("")
            filterEnty.suppName_=("")
            filterEnty.suppNos = ("")
            filterEnty.ordNos_=("")
            filterEnty.subSysNr_=("")
            filterEnty.artNos = ("")
            filterEnty.artDesc = ("")
            filterEnty.merGroupId = ("")
            filterEnty.subSysNr = ("")
            filterEnty.selStId = ms.allStores.map(_.id).mkString(",")
            filterEnty.isPreferredSt = false
            filterEnty.isrecievedOrders = false
            filterEnty.isNewDist = false
            filterEnty.isNotifiedOrders = false
            filterEnty.sgNr = ""
            bcflag = (filterEnty.isStocDistType && filterEnty.isNewDist || (filterEnty.isRushType && filterEnty.isNewDist))
            if (!bcflag) filterEnty.prmBC_=("")

            // filterEnty.promo_=("")
          }
        }
        onUpdateAssortment(target)
        puar.clearInput()
        assortment.clearInput()
        orderType.clearInput()
        dc.clearInput()
        isOrd.clearInput()
        isPreferSt.clearInput()
        isNewCriteria.clearInput()
        NotifiedOrder.clearInput()
        artSelect.clearInput()
        blockCodeForm.clearInput()

        target.add(puar)
        target.add(assortment)
        target.add(orderType)
        target.add(multiDc)
        target.add(dc)
        target.add(isNewCriteria)
        target.add(NotifiedOrder)
        target.add(ordNos)
        target.add(artSelect)
        target.add(artSelectWmc)
        target.add(ordTyeWmc)
        target.add(isOrd)
        target.add(artCheckview)
        target.add(typDcDateWmc)
        onUpdateViewBasedOnOrderType(target)
        target.add(suppName)
        target.add(suppNos)
        target.add(sgNr)
        target.add(subSysNo)
        target.add(artNos)
        target.add(artDesc)
        target.add(merchGrp)
        target.add(blockCodeForm)
        target.add(storeID)
        target.add(isPreferSt)
        storeSearch.getSelectedStoresMasterList()
        storeSearch.setSelectAllStatus()
        target.add(storeSearch)
        target.add(stViewCompWmc)
        target.add(osBtnwmc)

      }
    })
  }
  
  var puar = new DropDownChoice("puar", VarModel(filterEnty.puar, filterEnty.puar_=), puarList.distinct)
  puar.setOutputMarkupId(true)
  puar.setNullValid(false)
  f7FocusComp = puar
  form.add(puar)

  var assortment = new DropDownChoice("assortment", VarModel(filterEnty.assortment, filterEnty.assortment_=), assrtNameList)
  assortment.setOutputMarkupId(true)
  assortment.setNullValid(true)
  form.add(assortment)
  assortment.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })
  
  var orderType = new DropDownChoice("ordertype", VarModel(filterEnty.disOrdTyp, filterEnty.disOrdTyp_=), ordTypeLi)
  orderType.setOutputMarkupId(true)
  ordTyeWmc.add(orderType)
   
  /* Select new criteria check box */
   var isNewCriteria = MSAjaxCheckBox("isNewCriteria", VarModel(filterEnty.isNewDist,
    (bool: Boolean) => {
      filterEnty.isNewDist_=(bool);
      doCriteriaOperations()
        bcflag=(filterEnty.isStocDistType&&filterEnty.isNewDist || (filterEnty.isRushType && filterEnty.isNewDist))
           if(!bcflag)filterEnty.prmBC_=("")
         
    }),
    (target: AjaxRequestTarget) => {
       ms.removeMsg(target)
      ms.allStores = if (!filterEnty.isNewDist) { (ListBuffer().++=:(ms.storeInfoGlue.getAllStoresInfoMap().values.toList.map(ele => ms.omArtFunc(ele)))).sortBy(_.id) }
      else { (ListBuffer().++=:(RootApp.proxyMD.getStoreInfoMap().values.toList.map(ele => ms.omArtFunc(ele)))).sortBy(_.id) }
      storeSearch.reloadStores
      filterEnty.setDistributionKey_=(if(filterEnty.isNewDist)(RootApp.considerDistributionKey(filterEnty.puar)) else false)
      if (filterEnty.selStId != null && !filterEnty.selStId.equalsIgnoreCase("") && filterEnty.isNewDist && filterEnty.getDistributionKey) {
        val stMap = RootApp.getDistStList(filterEnty.puar)
        stMap.isEmpty match {
          case true =>
            doSetSelSts(List[String]())
            storeSearch._masterList.clear()
            ms.showErrorMsg(ms.getKeyVal("storeReqForKey"), target)
          case false =>
            val distStList = ms.storeMD.filter(ele => stMap.contains(ele.stHierLfd))
            filterEnty.selStId = distStList.sortBy(_.stNr).map(_.toString).mkString(",")
            doSetSelSts((filterEnty.selStId.split(",")).toList)
            storeSearch.getSelectedStoresMasterList()
            storeSearch.setSelectAllStatus()
        }
      }
      else if (filterEnty.selStId != null && !filterEnty.selStId.equalsIgnoreCase("") && filterEnty.isNewDist){ doSetSelSts((filterEnty.selStId.split(",")).toList)
      storeSearch.getSelectedStoresMasterList()
      storeSearch.setSelectAllStatus()
      }else{ doSetSelSts(ms.allStores.map(_.id).map(_.toString()).toList)
      storeSearch.getSelectedStoresMasterList()
      storeSearch.setSelectAllStatus()  
      }
      isEnable = if(filterEnty.isNewDist)RootApp.considerDistributionKey(filterEnty.puar) else false
     // storeSearch.getSelectedStoresMasterList()
     // storeSearch.setSelectAllStatus()
      target.add(storeSearch)
      target.add(stIdCompWmc)
      target.add(stViewCompWmc);
      target.add(osBtnwmc);
      target.add(orderType)
      target.add(ordTyeWmc); target.add(typDcDateWmc);
      showSuppView_=(filterEnty.isNewDist)
      bcflag = (filterEnty.isStocDistType && filterEnty.isNewDist || (filterEnty.isRushType && filterEnty.isNewDist))
      target.add(suppViewCompWmc); target.add(addlCriteriaWmc)
    },
    ordTyeWmc) (MSCompSettings(() => {filterEnty.isNewRequired}, () => true))
    isNewCriteria.setOutputMarkupId(true)
    
  val newDistLbl = ms.getKeyVal("omNew") 
  ordTyeWmc.add(MSLabel("omNewDist", VarModel(newDistLbl)) (MSCompSettings(() => {filterEnty.isNewRequired})))
  
  /* UFM-789  for displaying Notified orders, introduced notified button for stock order in OM filter */
  val isNotify = ms.getKeyVal("Notified") 
  ordTyeWmc.add(MSLabel("isNotified", VarModel(isNotify)) (MSCompSettings(() => {filterEnty.isNotifiedOrdRequired})))
 
  var NotifiedOrder = MSCheckBox("NotifiedOrdersCheck",VarModel(filterEnty.isNotifiedOrders,filterEnty.isNotifiedOrders_=))(MSCompSettings(() => {filterEnty.isNotifiedOrdRequired}, () => true))
  NotifiedOrder.setOutputMarkupId(true)
  ordTyeWmc.add(NotifiedOrder)
  
  
  var orderView = MSDropDownChoice("orderView", VarModel(filterEnty.orderView, filterEnty.orderView_=), orderViewLi)
  orderView.setOutputMarkupId(true)
  orderViewWmc.add(orderView)
  
  var artSelect = new DropDownChoice("artSelect", VarModel(filterEnty.artSelect, filterEnty.artSelect_=), artSelectList)
  artSelect.setOutputMarkupId(true)
  artSelectWmc.add(artSelect)
  
  artSelect.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      
    }
  })
  
   if (filterEnty.dcNos.isEmpty) {
    val defaultValue = ArrayBuffer[String]()
    if (sortDCDBList.size > 0) {
      defaultValue++=sortDCDBList
      filterEnty.dcNos.++=(defaultValue)
    }
  }
  
  var isDCDropDownVisible = (filterEnty.isStocDistType)
/*DC Dropdown choice*/
  var dc = MSDropDownChoice("dc", VarModel(filterEnty.dcNo, filterEnty.dcNo_=), dcDBList)(MSCompSettings(() => (isDCDropDownVisible)))
  dc.setOutputMarkupId(true)
  typDcDateWmc.add(dc)
  dc.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  })
var isDCMultipleChoice = (!filterEnty.isStocDistType) 
/*DC multiple choice*/
  var multiDc =MSListMultipleChoice("dclist",VarModel.forList(filterEnty.dcNos),dcDBList)(MSCompSettings(()=>(isDCMultipleChoice)))
  multiDc.setOutputMarkupId(true)
  multiDc.setMaxRows(3)
  typDcDateWmc.add(multiDc)
/**
   *  On change event on dcList filed
   */
  multiDc.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      filterEnty.dcNos_=(multiDc.getModel().getObject)
    }
  })
  var isOrdDayEnabled = true
  val ordDay = MSRichDateTextField("ordday", VarModel(filterEnty.ordDay, filterEnty.ordDay_=), typDcDateWmc) (MSCompSettings(() => true, () => isOrdDayEnabled))
  ordDay.setOutputMarkupId(true)
  
  var isDelDayFromEnabled = true
  val delDayFrom = MSRichDateTextField("deldayfrom", VarModel(filterEnty.delDayFrom, filterEnty.delDayFrom_=), typDcDateWmc) (MSCompSettings(() => true, () => isDelDayFromEnabled)) 
  delDayFrom.setOutputMarkupId(true)
  
  var isDelDayUntilEnabled = true
  val delDayUntil = MSRichDateTextField("deldayuntil", VarModel(filterEnty.delDayUntil, filterEnty.delDayUntil_=), typDcDateWmc) (MSCompSettings(() => true, () => isDelDayUntilEnabled))
  delDayUntil.setOutputMarkupId(true)
  
 if(isrecievedOrders.isNull() && isrecievedOrders.isEmpty())
 {
  if(coniderGre==true){
    filterEnty.isrecievedOrders=true
  }
  else
  {
    filterEnty.isrecievedOrders=false
  }
}
  var cotEnable=true
  val isOrdMSCSettings = (MSCompSettings(() => true, () => cotEnable))
  val isOrd = MSCheckBox("isRecievegre", VarModel(filterEnty.isrecievedOrders, filterEnty.isrecievedOrders_=))(isOrdMSCSettings)
  isOrd.setOutputMarkupId(true)
  artCheckview.add(isOrd)




 isOrd.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override    def onUpdate(target: AjaxRequestTarget) {
         //filterEnty.isrecievedOrders_=filterEnty.isrecievedOrders
        target.add(isOrd)
      }
      
   }
   )
  val storeID = MSRichGenTextField("storeID", VarModel(filterEnty.selStId, filterEnty.selStId_=))(MSCompSettings (() => true, () => false))
  storeID.setOutputMarkupId(true)
  stIdCompWmc.add(storeID)

    
   val isPreferSt = MSCheckBox("isPreferredSt", VarModel(filterEnty.isPreferredSt, filterEnty.isPreferredSt_=), isPreferred)
isPreferSt.setOutputMarkupId(true)

  isPreferSt.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      //filterEnty.isrecievedOrders_=filterEnty.isrecievedOrders
      target.add(isPreferSt)
    }

  }
   )
   
  var isEnable = if(filterEnty.isNewDist)RootApp.considerDistributionKey(filterEnty.puar) else false
  val isDistributionSettings = MSCompSettings (() => true, () => isEnable)
  val isDistribution = MSCheckBox("isDistribution", VarModel(filterEnty.getDistributionKey, filterEnty.setDistributionKey_=), isDistributionKey)(isDistributionSettings)
  isDistribution.setOutputMarkupId(true)
  isDistribution.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
       ms.removeMsg(target)
      storeSearch.reloadStores
      if (filterEnty.selStId != null && !filterEnty.selStId.equalsIgnoreCase("") && filterEnty.isNewDist && filterEnty.getDistributionKey) {
        val stMap = RootApp.getDistStList(filterEnty.puar)
        stMap.isEmpty match {
          case true =>
            doSetSelSts(List[String]())
            storeSearch._masterList.clear()
            ms.showErrorMsg(ms.getKeyVal("storeReqForKey"), target)
          case false =>
            val distStList = ms.storeMD.filter(ele => stMap.contains(ele.stHierLfd))
            distStList.map(_.toString).mkString(",")
            filterEnty.selStId = distStList.sortBy(_.stNr).map(_.toString).mkString(",")
            doSetSelSts((filterEnty.selStId.split(",")).toList)
            storeSearch.getSelectedStoresMasterList()
            storeSearch.setSelectAllStatus()
        }
      } else {
        doSetSelSts(ms.allStores.map(_.id).map(_.toString()).toList)
        storeSearch.getSelectedStoresMasterList()
        storeSearch.setSelectAllStatus()
      }
      target.add(storeSearch)
      target.add(stIdCompWmc)
      target.add(stViewCompWmc);
      target.add(isDistribution)
    }

  })

  /**
   * Based on order type dates fields are validated.
   */
  def doCriteriaOperations() = {
    filterEnty.disOrdTyp match {
      case STOC_TYP_UI => {
        /* filterEnty.ordDay      == null match {case true => filterEnty.ordDay_=(today);         case _ => /* Leave it as it is */}
        filterEnty.delDayFrom  == null match {case true => filterEnty.delDayFrom_=(tomorrow);  case _ => /* Leave it as it is */}
        filterEnty.delDayUntil == null match {case true => filterEnty.delDayUntil_=(tomorrow); case _ => /* Leave it as it is */} */
      isOrdDayEnabled = true; isDelDayFromEnabled = true; isDelDayUntilEnabled = true
      clearSupplierSearch
      }
      
      case STOC_DIST_TYP_UI => {
        filterEnty.isNewDist match {
          case true  => {
            filterEnty.ordDay_=(today); filterEnty.delDayUntil_=(null)
            isOrdDayEnabled = false; isDelDayFromEnabled = true; isDelDayUntilEnabled = false
            clearSupplierSearch
          }
          case false => { 
            val updatedDate = check4SIdDeldates(tomorrow)
            val validDate= if(updatedDate._1)
            {
              updatedDate._3
            }
            else
            {
              updatedDate._2
            }  
            filterEnty.delDayFrom_=(validDate)
            filterEnty.delDayUntil=(validDate)
            filterEnty.delDayFrom  == null match {case true => filterEnty.delDayFrom_=(validDate);  case _ => /* Leave it as it is */}
            isOrdDayEnabled = true;  isDelDayFromEnabled = true; isDelDayUntilEnabled = true 
            clearSupplierSearch
          }
        }
      }
      
      case RUSH_TYP_UI => {
        filterEnty.isNewDist match {
          case true  => {
            filterEnty.ordDay_=(today); filterEnty.delDayUntil_=(null)
            isOrdDayEnabled = false; isDelDayFromEnabled = true; isDelDayUntilEnabled = false
           if (filterEnty.savedFilter != null && !filterEnty.savedFilter.equals("") && rootSession.userPrefFilterEntity.omFilterMap != null && rootSession.userPrefFilterEntity.omFilterMap.size > 0 && rootSession.userPrefFilterEntity.omFilterMap.contains(filterEnty.savedFilter)) {
           val savedFilenty = rootSession.userPrefFilterEntity.omFilterMap.get(filterEnty.savedFilter)
             filterEnty.supNo=savedFilenty.supNo
             filterEnty.supName=savedFilenty.supName
             if(savedFilenty.isNewDist)filterEnty.dcNos_=(savedFilenty.dcNos)
             
           }
            filterEnty.suppNos_=(""); filterEnty.suppName_=("")
          }
          case false => {
            val updatedDate = check4SIdDeldates(tomorrow)
            val validDate= if(updatedDate._1)
            {
              updatedDate._3
            }
            else
            {
              updatedDate._2
            }  
            filterEnty.delDayFrom_=(validDate)
            filterEnty.delDayUntil=(validDate)
            filterEnty.delDayFrom  == null match {case true => filterEnty.delDayFrom_=(validDate);  case _ => /* Leave it as it is */}
            isOrdDayEnabled = true;  isDelDayFromEnabled = true; isDelDayUntilEnabled = true
            clearSupplierSearch
            ms.isOrderSchemaBtnEnable=false
            ms.isOrderSchemaBtnValDis=false
            ms.isOrderSchemaBtnValEnable=false
          }
        }
      }

      case BBXD_TYP_UI => {
        filterEnty.delDayFrom == null match { case true => filterEnty.delDayFrom_=(tomorrow); case _ => /* Leave it as it is */ }
        isOrdDayEnabled = true; isDelDayFromEnabled = true; isDelDayUntilEnabled = true
        clearSupplierSearch
      }
      
      case _ => log.info(" ****** None of the order type selected ******* ")
    }//end of ordTyp check.
  }//end of doCriteriaOperations
  
  def clearSupplierSearch() = { filterEnty.supNo_=(""); filterEnty.supName_=("") }
    
  /** Responds to Cancel button of a dialog */
  val showStSearchBtn = MSAjaxLink("showStSearchBtn",
    (target: AjaxRequestTarget) => {
      log.debug("Show st search component")
      showStoreView_=(!showStoreView)
      storeSearch.getSelectedStoresMasterList(isFrmFilter = isFromForm)
      storeSearch.setSelectAllStatus()
      target.add(storeSearch)
      target.add(stViewCompWmc)
       target.add(storeSearch.mainWmc)
    },
    (target: AjaxRequestTarget) => {
      log.debug("Error occurred while doing store search")
    })

  showStSearchBtn.setOutputMarkupId(true)
  stIdCompWmc.add(showStSearchBtn)
  
  val showStSearchLnk = MSAjaxLink("showStSearchLnk",
    (target: AjaxRequestTarget) => {
      log.debug("Do show article search")
    },
    (target: AjaxRequestTarget) => {
      log.error("error on call puarLink")
    })
  showStSearchLnk.setOutputMarkupId(true)
  showStSearchLnk.add(new MSLabel("stIDLabel", VarModel(vStIdLbl)))
  stIdCompWmc.add(showStSearchLnk)

  /**
   * To set the selected stores and related info.
   */
  def doSetSelSts(selSts: List[String]) = {
    var res = List[String]()
    if (filterEnty.isNewDist && filterEnty.getDistributionKey) {
      val stMap = RootApp.getDistStList(filterEnty.puar)
      val distStList = ms.storeMD.filter(ele => stMap.contains(ele.stHierLfd))
      val selectedSts = distStList.sortBy(_.stNr).filter(ele => selSts.contains(ele.stNr.toString())).map(_.stNr.toString)
      selectedSts.isEmpty match {
        case true =>
          filterEnty.selStIdLi.clear(); filterEnty.selStIdLi.appendAll(selSts); res = selSts
        case false => filterEnty.selStIdLi.clear(); filterEnty.selStIdLi.appendAll(selectedSts); res = selectedSts
      }
    } else {
      filterEnty.selStIdLi.clear(); filterEnty.selStIdLi.appendAll(selSts)
      res = selSts
    }
    selSts.size match {
      case x if (x == 0) => { filterEnty.selStId_=(res.mkString(",")); vStIdLbl_=(" ") }
      case x if (x == 1) => { filterEnty.selStId_=(res.mkString(",")); vStIdLbl_=(getAllStores.filter(_.id == res.head.toInt).head.name) }
      case _             => { filterEnty.selStId_=(res.mkString(",")); vStIdLbl_=("several") }
    }
  }
  
  val storeSearch = OMStoreSearch("StSearchComp", this)
  storeSearch.setOutputMarkupId(true)
  stViewCompWmc.add(storeSearch)
  
  val suppSearch = OMSuppSearchPanel("suppSearchComp", filterEnty, ms)
  suppSearch.setOutputMarkupId(true)
  suppViewCompWmc.add(suppSearch)

  /** Order type is changed */
  orderType.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      filterEnty.disOrdTyp match {
        case STOC_TYP_UI => {
          log.info(" STOC_TYP is selected ")
          filterEnty.isNewDist_=(false)
          /* vStIdLbl_=(" "); filterEnty.selStId_=(" "); filterEnty.selStIdLi.clear() */
           bcflag=(filterEnty.isStocDistType&&filterEnty.isNewDist || (filterEnty.isRushType && filterEnty.isNewDist)) 
           if(!bcflag)filterEnty.prmBC_=("")
            //isDCDropDownVisible = (filterEnty.isStocType || filterEnty.isStocDistType || filterEnty.ordType == "STOC")
            //isDCMultipleChoice = (!filterEnty.isStocType && !filterEnty.isStocDistType && filterEnty.ordType != "STOC")
            isDCDropDownVisible = (filterEnty.isStocDistType)
            isDCMultipleChoice = (!filterEnty.isStocDistType)
          doCriteriaOperations()
          /* target.add(ordTyeWmc) */
          target.add(typDcDateWmc); target.add(stIdCompWmc); target.add(stViewCompWmc); target.add(suppViewCompWmc); target.add(addlCriteriaWmc)
        }
        case STOC_DIST_TYP_UI => {
          log.info(" STOC_DIST_TYP is selected ")
          if (filterEnty.savedFilter != null && !filterEnty.savedFilter.equals("") && rootSession.userPrefFilterEntity.omFilterMap != null && rootSession.userPrefFilterEntity.omFilterMap.size > 0 && rootSession.userPrefFilterEntity.omFilterMap.contains(filterEnty.savedFilter)) {
            val savedFilenty = rootSession.userPrefFilterEntity.omFilterMap.get(filterEnty.savedFilter)
            filterEnty.isNewDist_=(savedFilenty.isNewDist)
          } else filterEnty.isNewDist_=(false)
          doCriteriaOperations()
           bcflag=(filterEnty.isStocDistType&&filterEnty.isNewDist || (filterEnty.isRushType && filterEnty.isNewDist)) 
           if(!bcflag)filterEnty.prmBC_=("")
            isDCDropDownVisible = (filterEnty.isStocType || filterEnty.isStocDistType || filterEnty.ordType == "STOC")
            isDCMultipleChoice = (!filterEnty.isStocType && !filterEnty.isStocDistType && filterEnty.ordType != "STOC")
            if (!filterEnty.isNewDist) {
            storeSearch.reloadStores
            doSetSelSts(ms.allStores.map(_.id).map(_.toString()).toList)
            storeSearch.getSelectedStoresMasterList()
            storeSearch.setSelectAllStatus()
          }
          target.add(ordTyeWmc); target.add(typDcDateWmc); target.add(stIdCompWmc); target.add(stViewCompWmc); target.add(suppViewCompWmc); target.add(addlCriteriaWmc)
        }
        case RUSH_TYP_UI => {
          log.info(" RUSH_TYP is selected ")
          if (filterEnty.savedFilter != null && !filterEnty.savedFilter.equals("") && rootSession.userPrefFilterEntity.omFilterMap != null && rootSession.userPrefFilterEntity.omFilterMap.size > 0 && rootSession.userPrefFilterEntity.omFilterMap.contains(filterEnty.savedFilter)) {
            val savedFilenty = rootSession.userPrefFilterEntity.omFilterMap.get(filterEnty.savedFilter)
            filterEnty.isNewDist_=(savedFilenty.isNewDist)
          } else filterEnty.isNewDist_=(false)
          doCriteriaOperations()
          showSuppView_=(filterEnty.isNewDist)
           bcflag=(filterEnty.isStocDistType&&filterEnty.isNewDist || (filterEnty.isRushType && filterEnty.isNewDist)) 
           if(!bcflag)filterEnty.prmBC_=("")
            isDCDropDownVisible = (filterEnty.isStocType || filterEnty.isStocDistType || filterEnty.ordType == "STOC")
            isDCMultipleChoice = (!filterEnty.isStocType && !filterEnty.isStocDistType && filterEnty.ordType != "STOC")
           if (!filterEnty.isNewDist) {
            storeSearch.reloadStores
            doSetSelSts(ms.allStores.map(_.id).map(_.toString()).toList)
            storeSearch.getSelectedStoresMasterList()
            storeSearch.setSelectAllStatus()
          }
          target.add(ordTyeWmc); target.add(typDcDateWmc); target.add(stIdCompWmc); target.add(stViewCompWmc); target.add(suppViewCompWmc); target.add(addlCriteriaWmc);
          target.add(osBtnwmc);
        }
        case BBXD_TYP_UI => {
          log.info(" BBXD_TYP is selected ")
          filterEnty.isNewDist_=(false)
          doCriteriaOperations()
           bcflag=(filterEnty.isStocDistType&&filterEnty.isNewDist || (filterEnty.isRushType && filterEnty.isNewDist)) 
           if(!bcflag)filterEnty.prmBC_=("")
            isDCDropDownVisible = (filterEnty.isStocType || filterEnty.isStocDistType || filterEnty.ordType == "STOC")
            isDCMultipleChoice = (!filterEnty.isStocType && !filterEnty.isStocDistType && filterEnty.ordType != "STOC")
           if (!filterEnty.isNewDist) {
            storeSearch.reloadStores
            doSetSelSts(ms.allStores.map(_.id).map(_.toString()).toList)
            storeSearch.getSelectedStoresMasterList()
            storeSearch.setSelectAllStatus()
          }
          target.add(ordTyeWmc); target.add(typDcDateWmc); target.add(stIdCompWmc); target.add(stViewCompWmc); target.add(suppViewCompWmc); target.add(addlCriteriaWmc)
        }
        case _ => log.error(" ****** Un supported type ******* ")
      }
    }
  }) //end of delDayUntil
  
  /**check the ordery date valid or not */
  ordDay.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (filterEnty.ordDay != null && filterEnty.delDayFrom != null) {
        if (filterEnty.ordDay.getTime > filterEnty.delDayFrom.getTime) {
          filterEnty.delDayFrom = new Date(filterEnty.ordDay.getTime + oneDay)
          target.add(delDayFrom)
          filterEnty.delDayUntil = new Date(filterEnty.ordDay.getTime + oneDay)
          target.add(delDayUntil)
        }
      }
    }
  })
  
  /**check the delivery date from valid or not */
  delDayFrom.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (filterEnty.delDayUntil != null && filterEnty.delDayFrom != null) {
        if (filterEnty.delDayUntil.getTime < filterEnty.delDayFrom.getTime ) {
          filterEnty.delDayUntil = filterEnty.delDayFrom
          target.add(delDayUntil)
        }
      }
      
      if (filterEnty.ordDay != null && filterEnty.delDayFrom != null && (DateUtil.isPastDate(filterEnty.delDayFrom)) && ((filterEnty.isRushType && filterEnty.isNewDist) || (filterEnty.isStocDistType && filterEnty.isNewDist))) {
            filterEnty.delDayFrom= DateUtil.getDate(pDelDayFrom) 
            target.add(delDayFrom)         
       }
      
      if (filterEnty.ordDay != null && filterEnty.delDayFrom != null) {
        if (filterEnty.ordDay.getTime > filterEnty.delDayFrom.getTime) {
          filterEnty.ordDay = new Date(filterEnty.delDayFrom.getTime - oneDay)
          target.add(ordDay)
        }
      }
      /*History to curret or vice versa new check box enable/disable 
      if(filterEnty.delDayFrom != null) 
        target.add(ordTyeWmc)*/
    
      ms.removeMsg(target)
      val  validateTuple = check4SIdDeldates(filterEnty.delDayFrom)
      if(validateTuple._1 && (!DateUtil.isPastDate(filterEnty.delDayFrom)) && ((filterEnty.isRushType && filterEnty.isNewDist) || (filterEnty.isStocDistType && filterEnty.isNewDist)))
      showOmDelDayModal(target, modals, filterEnty,validateTuple)
      if (ms.isOrderSchemaBtnEnable || ms.isOrderSchemaBtnValDis || ms.isOrderSchemaBtnValEnable)
      {
        ms.isOrderSchemaBtnDis=false
      }
    }

  }) //End of delivery day From validation
  
  /**
   * check the delivery until date valid or not 
   */
  delDayUntil.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      if (filterEnty.delDayUntil != null && filterEnty.delDayFrom != null) {
        if (filterEnty.delDayUntil.getTime < filterEnty.delDayFrom.getTime) {
          filterEnty.delDayFrom = filterEnty.delDayUntil
          target.add(delDayFrom)
        }
      }
      if (filterEnty.ordDay != null && filterEnty.delDayFrom != null) {
        if (filterEnty.ordDay.getTime > filterEnty.delDayFrom.getTime) {
          filterEnty.ordDay = new Date(filterEnty.delDayFrom.getTime - oneDay)
          target.add(ordDay)
        }
      }
    }
  }) //end of delDayUntil
  
  val ordNos = MSRichGenTextField("ordernos", VarModel(filterEnty.ordNos, filterEnty.ordNos_=))
  ordNos.setOutputMarkupId(true)
  ordNos.add(new PatternValidator("[0-9,; ]+"))
  addlCriteriaWmc.add(ordNos)
 
 // UFM-187: As a buyer i must have the possibility to search in OM only by purchase order number to save time and avoid mistakes/empty results  
   var omOrderSearchBtn = MSAjaxSubmitLink("omOrderSearchBtn", form,
    (target: AjaxRequestTarget, form: Form[_]) => {
      ms.removeMsg(target)
        reloadFilterList(target)
        target.appendJavaScript("Wicket.Window.get().center();")
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      log.error("Error occured")
    })
    
  addlCriteriaWmc.add(omOrderSearchBtn)
  
   
 
  val suppNos = MSRichGenTextField("suppnos", VarModel(filterEnty.suppNos, filterEnty.suppNos_=)) (MSCompSettings(() => true, () => !(filterEnty.isRushType && filterEnty.isNewDist) ))
  suppNos.setOutputMarkupId(true)
  suppNos.add(new PatternValidator("[0-9,; ]+"))
  addlCriteriaWmc.add(suppNos)
  
  val suppName = MSRichGenTextField[String]("suppname", VarModel(filterEnty.suppName, filterEnty.suppName_=)) (MSCompSettings(() => true, () => !(filterEnty.isRushType && filterEnty.isNewDist) ))
  suppName.setOutputMarkupId(true)
  addlCriteriaWmc.add(suppName)
  
  val sgNr = MSRichGenTextField("sgnr", VarModel(filterEnty.sgNr, filterEnty.sgNr_=))
  sgNr.setOutputMarkupId(true)
  sgNr.add(new PatternValidator("[0-9,; ]+"))
  addlCriteriaWmc.add(sgNr)
  
  val artNos = MSRichGenTextField("artnos", VarModel(filterEnty.artNos, filterEnty.artNos_=))
  artNos.setOutputMarkupId(true)
  artNos.add(new PatternValidator("[0-9,; ]+"))
  addlCriteriaWmc.add(artNos)
  
  val subSysNo = MSRichGenTextField("subsysnr", VarModel(filterEnty.subSysNr, filterEnty.subSysNr_=))
  subSysNo.setOutputMarkupId(true)
  subSysNo.add(new PatternValidator("[0-9,; ]+"))
  addlCriteriaWmc.add(subSysNo)

  val artDesc = MSRichGenTextField("artdesc", VarModel(filterEnty.artDesc, filterEnty.artDesc_=))
  artDesc.setOutputMarkupId(true)
  addlCriteriaWmc.add(artDesc)  
  
  val merchGrp =  MSRichGenTextField("merchGrp", VarModel(filterEnty.merGroupId, filterEnty.merGroupId_=))
  merchGrp.setOutputMarkupId(true)
  addlCriteriaWmc.add(merchGrp)
  
  val isBCodeMSCSettings = (MSCompSettings(() => true, () =>bcBool))
  var blockCodeForm = MSDropDownChoice("blockCode", VarModel(filterEnty.prmBC, filterEnty.prmBC_=), bcList.distinct.toList, addlCriteriaWmc, false)(isBCodeMSCSettings)
  blockCodeForm.setOutputMarkupId(true)
  blockCodeForm.setNullValid(true)
  addlCriteriaWmc.add(blockCodeForm)
  
   blockCodeForm.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
  }) 
 
 /**
  *  On change event on Assortment filed
  */
  puar.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
       ms.removeMsg(target)
      val assortList = assrtdbList.filter(elePuar => elePuar.puar == filterEnty.puar)
      buildFreshMap(assortList)
      var coniderGre1 = RootApp.considerOnlyGRE(filterEnty.puar)
      val isDistributionKey = if (filterEnty.isNewDist)RootApp.considerDistributionKey(filterEnty.puar) else false
      filterEnty.setDistributionKey_=(isDistributionKey)
      isEnable = isDistributionKey
      var savedFilter: OMFilterEntity = null
      if (rootSession.userPrefFilterEntity != null && rootSession.userPrefFilterEntity.omFilterMap.size > 0 && rootSession.userPrefFilterEntity.omFilterMap.contains(filterEnty.savedFilter)) {
        savedFilter = rootSession.userPrefFilterEntity.omFilterMap.get(filterEnty.savedFilter)
      }
      if (coniderGre1 == true) {
        cotEnable = true
        if (savedFilter != null) filterEnty.isrecievedOrders = savedFilter.isrecievedOrders else filterEnty.isrecievedOrders = true

      } else {

        cotEnable = true
        if (savedFilter != null) filterEnty.isrecievedOrders = savedFilter.isrecievedOrders else filterEnty.isrecievedOrders = false
      }
       storeSearch.reloadStores
      if (filterEnty.selStId != null && !filterEnty.selStId.equalsIgnoreCase("") && filterEnty.isNewDist && filterEnty.getDistributionKey) {
        val stMap = RootApp.getDistStList(filterEnty.puar)
        stMap.isEmpty match {
          case true => 
             doSetSelSts(List[String]())
             storeSearch._masterList.clear()
             ms.showErrorMsg(ms.getKeyVal("storeReqForKey"), target)
          case false =>
            val distStList = ms.storeMD.filter(ele => stMap.contains(ele.stHierLfd))
            distStList.map(_.toString).mkString(",")
            filterEnty.selStId = distStList.sortBy(_.stNr).map(_.toString).mkString(",")
            doSetSelSts((filterEnty.selStId.split(",")).toList)
            storeSearch.getSelectedStoresMasterList()
            storeSearch.setSelectAllStatus()
        }
      } 
      else {doSetSelSts(ms.allStores.map(_.id).map(_.toString()).toList)
      storeSearch.getSelectedStoresMasterList()
      storeSearch.setSelectAllStatus()
      }
     // storeSearch.setSelectAllStatus()
      target.add(storeSearch)
      target.add(stIdCompWmc)
      target.add(stViewCompWmc);
      target.add(isOrd)
      target.add(assortment)
      target.add(isDistribution)
       //target.add(artCheckview)
    }
  })

  /**
   * To check whether the given filter criteria is valid or not.
   */
  def isValidFilterCriteria(target: AjaxRequestTarget): Boolean = {    
    var sbRes = new StringBuffer()
    
     /* Check Whether PUAR is valid or not */
    sbRes = validate.isValidPuarCriteria(filterEnty)
    if (sbRes != null) { ms.showErrorMsg(sbRes.toString(), target); return false }
    

    var result = true
    filterEnty.disOrdTyp match {
      case STOC_TYP_UI      => result = doStocTypValidation(target)
      case STOC_DIST_TYP_UI => result = doStocDistTypValidation(target)
      case RUSH_TYP_UI      => result = doRushTypValidation(target)
      case BBXD_TYP_UI      => result = doBbxdTypValidation(target)
      case _ => log.error(" ****** Un supported type ******* ")
    }
    result
  } //end of doValidate

  /**
   * Do stoc type related validations
   */
  def doStocTypValidation(target: AjaxRequestTarget): Boolean = {
    var result = true
    var sbRes = new StringBuffer()
    sbRes = validate.isValidOrdDay(filterEnty)
    (sbRes.length > 0) match {
      case true => { ms.showErrorMsg(sbRes.toString(), target); result = false }
      case false => {
        sbRes = validate.isEmptyOrdDelDay(filterEnty)
        (sbRes.length > 0) match {
          case true => {
            ms.showErrorMsg(sbRes.toString(), target); result = false
          }
          case false => /* Do nothing */
        }
      }
    }

    result
  }//end of doStocTypValidation

  /**
   * Do stoc dist type related validations
   */
  def doStocDistTypValidation(target: AjaxRequestTarget): Boolean = {
    var result = true
    var sbRes = new StringBuffer()
    sbRes = validate.isValidOrdDay(filterEnty)
    (sbRes.length > 0) match {
      case true  => { ms.showErrorMsg(sbRes.toString(), target); result = false }
      case false => {
        sbRes = validate.isValidDelDayFrom(filterEnty)
       (sbRes.length > 0) match {
          case true  => { ms.showErrorMsg(sbRes.toString(), target); result = false }
          case false => /* Do nothing */
        }
      }
    }
    
    result
  }//end of doStocDistTypValidation
  
  /**
   * Do rush type related validations
   */
  def doRushTypValidation(target: AjaxRequestTarget): Boolean = {
    var result = true
    var sbRes  = new StringBuffer()
    /** Check the Order Day   search is valid or not */
    sbRes = validate.isValidOrdDay(filterEnty)
    (sbRes.length > 0) match {
      case true  => { ms.showErrorMsg(sbRes.toString(), target); result = false }
      case false => {
        sbRes = validate.isValidDelDayFrom(filterEnty)
       (sbRes.length > 0) match {
          case true  => { ms.showErrorMsg(sbRes.toString(), target); result = false }
          case false => {
            sbRes = validate.isSupplierExists(filterEnty)
            (sbRes.length > 0) match {
              case true => { ms.showErrorMsg(sbRes.toString(), target); result = false }
              case false => /* Do nothing */
            }
          }
        }
      }
    }
    
    result
  }//end of doRushTypValidation
  
  /**
   * Do rush type related validations
   */
  def doBbxdTypValidation(target: AjaxRequestTarget): Boolean = {
    var result = true
    var sbRes = new StringBuffer()
    sbRes = validate.isValidOrdDay(filterEnty)
    (sbRes.length > 0) match {
      case true  => { ms.showErrorMsg(sbRes.toString(), target); result = false }
      case false => {
        sbRes = validate.isValidDelDayFrom(filterEnty)
        (sbRes.length > 0) match {
          case true => { ms.showErrorMsg(sbRes.toString(), target); result = false }
          case false => /* Do nothing */
        }
      }
    }
    
    result
  } //end of doBbxdTypValidation

  def reloadFilterList(target: AjaxRequestTarget) {
    val resultEnty = (getOMfiltGlue.getOmFiltList(filterEnty))
    if (resultEnty != null) {
      if ((resultEnty.ordType == RootAppConstants.BBSU_TYP) || (resultEnty.ordType == RootAppConstants.BBST_TYP)) resultEnty.ordType = RootAppConstants.BBXD_TYP_UI
      if ((resultEnty.ordType == RootAppConstants.RUSU_TYP)) resultEnty.ordType = RootAppConstants.RUSH_TYP_UI
	  if ((resultEnty.ordType == RootAppConstants.STOC_TYP)) resultEnty.ordType = RootAppConstants.STOC_TYP_UI
      val assortList = assrtdbList.filter(resultEntyPuar => resultEntyPuar.puar == resultEnty.puar)
      buildFreshMap(assortList)
      val isExist = ordTypeLi.contains(resultEnty.ordType)
      filterEnty.puar_=(resultEnty.puar)
      filterEnty.assortment_=(resultEnty.assortment)
      filterEnty.disOrdTyp_=(resultEnty.ordType)
      filterEnty.dcNo_=(resultEnty.dcNo)
      filterEnty.ordDay_=(resultEnty.ordDay)
      filterEnty.delDayFrom_=(resultEnty.delDayFrom)
      filterEnty.delDayUntil_=(resultEnty.delDayFrom)
      filterEnty.ordNos_=(resultEnty.ordNos)
      filterEnty.isNewDist_=(resultEnty.isNewDist)
      filterEnty.isNotifiedOrders_=(resultEnty.isNotifiedOrders)
      if ((resultEnty.ordType == RootAppConstants.RUSH_TYP_UI) || (resultEnty.ordType == RootAppConstants.BBXD_TYP_UI) || (resultEnty.ordType == RootAppConstants.STOC_TYP_UI)) {
         if ((resultEnty.ordType == RootAppConstants.RUSH_TYP_UI) && filterEnty.isNewDist) {
          filterEnty.supNo_=(resultEnty.supNo)
          filterEnty.supName_=(resultEnty.supName)
        }
        var selectedDCVal = ArrayBuffer[String]()
        if (resultEnty.dcNo != null && !resultEnty.dcNo.isEmpty() && resultEnty.dcNo != " ") {
          selectedDCVal.clear()
          resultEnty.dcNo.split(",").foreach((s: String) => selectedDCVal.add(s.trim))
        } else {
          selectedDCVal.clear()
        }
		//isDCDropDownVisible = (filterEnty.isStocType || filterEnty.isStocDistType || filterEnty.ordType == "STOC")
        //isDCMultipleChoice = (!filterEnty.isStocType && !filterEnty.isStocDistType && filterEnty.ordType != "STOC")
        isDCDropDownVisible = (filterEnty.isStocDistType)
        isDCMultipleChoice = (!filterEnty.isStocDistType)
        filterEnty.dcNos = (selectedDCVal)
        val modelObject = multiDc.getModel()
        modelObject.setObject(filterEnty.dcNos)
        multiDc.setModel(modelObject)
      } /*else if ((resultEnty.ordType == RootAppConstants.RUSH_TYP_UI) || (resultEnty.ordType == RootAppConstants.BBXD_TYP_UI)) {
        var selectedDCVal = ArrayBuffer[String]()
        if (resultEnty.dcNo != null && !resultEnty.dcNo.isEmpty() && resultEnty.dcNo != " ") {
          selectedDCVal.clear()
          resultEnty.dcNo.split(",").foreach((s: String) => selectedDCVal.add(s.trim))
        } else {
          selectedDCVal.clear()
        }
        isDCDropDownVisible = (filterEnty.isStocType || filterEnty.isStocDistType || filterEnty.ordType == "STOC")
        isDCMultipleChoice = (!filterEnty.isStocType && !filterEnty.isStocDistType && filterEnty.ordType != "STOC")
        filterEnty.dcNos = (selectedDCVal)
        val modelObject = multiDc.getModel()
        modelObject.setObject(filterEnty.dcNos)
        multiDc.setModel(modelObject)
      }*/
    } else {
      ms.showErrorMsg(orderNoMand, target)
    }
    target.add(puar);
    target.add(assortment)
    target.add(orderType)
   //target.add(multiDc)
   //target.add(dc)
    target.add(ordDay)
    target.add(delDayFrom)
    target.add(delDayUntil)
    target.add(ordNos)
    target.add(ordTyeWmc)
    target.add(typDcDateWmc);
    if ((resultEnty.ordType == RootAppConstants.RUSH_TYP_UI) && filterEnty.isNewDist)
      target.add(suppViewCompWmc)
  }
  
  
  var isFromOK = false
  /** Responds to OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
      if (isValidFilterCriteria(target)) {
      isFromOK = true
        onExecute(target)
      }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okSubmitLink)

  
  /** Responds to Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })

  form.add(lnk)

  val webmarkup = new WebMarkupContainer("savebtnwmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(true)

    }
  } //end of btnwmc  
  webmarkup.setOutputMarkupId(true)
  webmarkup.setOutputMarkupPlaceholderTag(true)
  form.add(webmarkup)
  
  webmarkup.add(MSAjaxLink("saveFilterCreteria",
    (target: AjaxRequestTarget) => {
      showSaveOmFilterModal(target, modals, filterEnty)
    }, (target: AjaxRequestTarget) => {
      onAbort(target)
    }, webmarkup, toolTip = ms.getKeyVal("savedFilterChanges"))(MSCompSettings(() => true, () => true)))

  def showSaveOmFilterModal(target: AjaxRequestTarget, modal: ModalWindow, filterEnty: OMFilterEntity) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val modalpanel = new OMFilterSavePanel(modal.getContentId, modal, filterEnty, ms, this)
    modal.setContent(modalpanel)
    modal.setTitle("Filter Saving:")
    modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    modal.setAutoSize(true)
    modal.show(target)
  } 

  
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
      (rootSession.userPrefFilterEntity != null && rootSession.userPrefFilterEntity.omFilterMap.size > 0 && rootSession.userPrefFilterEntity.omFilterMap.containsKey(filterEnty.savedFilter)) match {
        case true => {
          rootSession.userPrefFilterEntity.omFilterMap.remove(filterEnty.savedFilter)
          rootSession.removeUserFilterPreferencesInDB()
          savedFilterList.clear()
          savedFilterList ++= (rootSession.userPrefFilterEntity.omFilterMap.keySet().toList.sortBy { ele => ele.toLowerCase() })
          filterEnty.savedFilter_=("")
          target.add(savedFilter)
          clearSelectedData(target)
          ms.showInfoMsg(ms.getKeyVal("SaveFilterRemoved"), target)
        }
        case false => //nothing to do
      }

    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    }, wmc, toolTip = ms.getKeyVal("removeFilterChanges"))(MSCompSettings(() => true, () => true))
  wmc.add(lnk1)
 /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onkeyup");

 /**
  *  Get the assortment for the selected puar
  */
  def buildFreshMap(filterDataList: List[AssortmentEntity]) = {
    assrtNameList.clear()
    for (le <- filterDataList) {
      assrtNameList += le.assrtName
    } //end of for loop     
  } //end of buildFreshMap 
  
  def onExecute = (target:AjaxRequestTarget) => {
    log.trace("called onExecute")
    if(isFromOK) 
      doOnExecute(target)
    else if(isValidFilterCriteria(target)) 
      doOnExecute(target)
        isFromOK = false
  } //end of onExecute  

  
  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
    /* if F8 shall be limited to execute only when modal is shown ... */    
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      var assName = ""
      try {
        /* Define PageParameters with new entry params */
        var submitParameters: PageParameters = new PageParameters
        submitParameters.set("paramsSavedFilter", filterEnty.savedFilter)
        submitParameters.set("paramPUAR", filterEnty.puar.toInt)
        submitParameters.set("paramAssortment", filterEnty.assortment)
       
        submitParameters.set("paramOrderType", filterEnty.disOrdTyp)
        //submitParameters.set("paramDc", filterEnty.dcNo)
        if (filterEnty.ordType.equalsIgnoreCase("BBXD RUSH") || filterEnty.ordType.equalsIgnoreCase("BBXD") || filterEnty.ordType.equalsIgnoreCase("STOC")){
          submitParameters.set("paramDcList", filterEnty.dcNos.mkString(","))
          submitParameters.set("paramDc", filterEnty.dcNos.mkString(","))
        }
        else{
          submitParameters.set("paramDcList", "")
          submitParameters.set("paramDc", filterEnty.dcNo)
        }
        submitParameters.set("paramOrderDay", if(filterEnty.ordDay == null) "" else dateFormat format filterEnty.ordDay toString)
        submitParameters.set("paramDelDayFrom", if(filterEnty.delDayFrom == null) "" else dateFormat format filterEnty.delDayFrom toString)
        submitParameters.set("paramDelDayUntil", if(filterEnty.delDayUntil == null) "" else dateFormat format filterEnty.delDayUntil toString)
        submitParameters.set("paramOrdNos", if(filterEnty.ordNos == null) "" else filterEnty.ordNos)
        submitParameters.set("paramSuppNos", if(filterEnty.suppNos == null) "" else filterEnty.suppNos)
        submitParameters.set("paramSuppName", if(filterEnty.suppName == null) "" else filterEnty.suppName)
        submitParameters.set("paramSupNo", if(filterEnty.supNo == null) "" else filterEnty.supNo)
        submitParameters.set("paramSupName", if(filterEnty.supName == null) "" else filterEnty.supName)
        submitParameters.set("paramArtNos", if(filterEnty.artNos == null) "" else filterEnty.artNos)
        submitParameters.set("paramSgNr", if(filterEnty.sgNr == null) "" else filterEnty.sgNr)
        submitParameters.set("paramSubSysNr", if(filterEnty.subSysNr == null) "" else filterEnty.subSysNr)
        submitParameters.set("paramArtDesc", if(filterEnty.artDesc == null) "" else filterEnty.artDesc)
        submitParameters.set("paramSelStNos", filterEnty.selStIdLi.mkString(","))
        submitParameters.set("paramStIdLbl", vStIdLbl)
        submitParameters.set("paramIsNewDist", filterEnty.isNewDist)
        submitParameters.set("paramIsNotifiedStocOrds", filterEnty.isNotifiedOrders)
        submitParameters.set("paramisrecievedOrders", filterEnty.isrecievedOrders)        
        submitParameters.set("paramisPreferredSt", filterEnty.isPreferredSt)
        submitParameters.set("paramOrderView", filterEnty.orderView )        
        submitParameters.set("paramMerchGrp",if(filterEnty.merGroupId == null) ""else filterEnty.merGroupId)
        submitParameters.set("paramArtSelect", if(filterEnty.isNewDist)filterEnty.artSelect else ONLY_ORD)
        submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
        submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
        submitParameters.set("paramBC", filterEnty.prmBC) 
        submitParameters.set("paramOrderSchemaBtnDis", ms.isOrderSchemaBtnDis)
        submitParameters.set("paramOrderSchemaBtnEnable", ms.isOrderSchemaBtnEnable)
        submitParameters.set("paramOrderSchemaBtnValDis", ms.isOrderSchemaBtnValDis)
        submitParameters.set("paramOrderSchemaBtnValEnable", ms.isOrderSchemaBtnValEnable)
        submitParameters.set("paramDistributionKey", filterEnty.getDistributionKey)
        /* To differentiate whether it is from main screen or from filter */
        submitParameters.set("isFromfilter", "true")

        log.debug("submitparameter for OM: " + submitParameters)
        /* In order to address the QC:22333 - Disable modal window to prevent multiple clicks*/
        // setResponsePage(classOf[OMScreen], submitParameters)

        if (filterEnty.ordType.equals(RootAppConstants.RUSH_TYP) || filterEnty.ordType.equals(RootAppConstants.BBXD_TYP)) {
          val dcnos=filterEnty.dcNos
         var validateTuple: (Boolean, Date, Date)=null
          val filterSelectedDCsWithDeldays:ListBuffer[OMXDDCDeldayHolidayEntity]= new ListBuffer[OMXDDCDeldayHolidayEntity]() 
          dcnos.foreach { ele => 
              validateTuple = check4DCSDeldates(filterEnty,ele.toInt)
              filterSelectedDCsWithDeldays.+=(OMXDDCDeldayHolidayEntity(ele.toInt,DateUtil.formatDate(validateTuple._2),validateTuple._3,validateTuple._1))  
            }
          if (!filterSelectedDCsWithDeldays.toList.isEmpty && filterSelectedDCsWithDeldays.filter { dc => (dc.changed) }.length>=1){
            showSaveFilterModal(target, modals, filterEnty, submitParameters, validateTuple,filterSelectedDCsWithDeldays)           
          } else {
            val deldayDcNosList:ListBuffer[(Int,String)]=new ListBuffer[(Int,String)]()
            filterSelectedDCsWithDeldays.foreach { ele=> (deldayDcNosList.+=((ele.dcNo,dateFormat.format(ele.recalculatedDelday) toString)))}
            submitParameters.set("deldayDcNos",deldayDcNosList.distinct.mkString(";"))
            ms.yellowPanel.isModalEnabled = false
            target.add(ms.getYellowPanel.modalpanel)
            val url = urlFor(classOf[OMScreen], submitParameters)
            target.appendJavaScript("window.location='" + url + "';")
          }
        } 
        else {
          ms.yellowPanel.isModalEnabled = false
          target.add(ms.getYellowPanel.modalpanel)
          val url = urlFor(classOf[OMScreen], submitParameters)
          target.appendJavaScript("window.location='" + url + "';")         
        }
      } catch {
        case e:Throwable => log.error("Unable to set the selected values in filter:" ,e)
      }//end of try.
    } else {
      log.debug("called F8, but no modal.shown ...")
    } //end of model visibility check.
  }//end of doOnExecute
 
 /**
  * Will respond for dialog abort.
  */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  }
  def saturdayCheck(date:Date,dcNo:Int):Boolean={  
    if(DateUtil.isSaturday(date)){  
          val satSunHoli=  dcSatSunHoliMap.get(dcNo).getOrElse(0,0,0)
         if(satSunHoli._1==0) false
         else true    
     } 
     else
       false
  }
  
  def sundayCheck(date:Date,dcNo:Int):Boolean={   
    if(DateUtil.isSunday(date)){
           val satSunHoli=  dcSatSunHoliMap.get(dcNo).getOrElse(0,0,0)
         if(satSunHoli._2==0) false
         else true
       }
     else 
       false
  }
  def holidayCheck(date:Date,dcNo:Int):Boolean={   
   if (realholidays.contains(date)){
     val satSunHoli=  dcSatSunHoliMap.get(dcNo).getOrElse(0,0,0)
         if(satSunHoli._3==0) false
         else true
         }
   else false            
  }
   def check4DCSDeldates(sqsEntity: OMFilterEntity,dc_no:Int): (Boolean, Date, Date) = {
    var checkDcDelday: (Boolean, Date, Date) = null
    try {
      val result = SCCommonUtil.calLeadtimeCorrDelDate(actualParamConfig.considerSunLeadtimeCorr, Some(actualParamConfig.corrLeadtimeBBXD), sqsEntity.delDayFrom)
      if(sqsEntity.ordDay==null)sqsEntity.ordDay=today
      val modifiedDate = SCCommonUtil.calLeadtimeCorrDelDateForDC(dc_no, sqsEntity.ordDay, sqsEntity.delDayFrom)
      val isHoliday = saturdayCheck(result, dc_no) || sundayCheck(result, dc_no) || holidayCheck(result, dc_no)
      if (isHoliday) checkDcDelday = (true, result, modifiedDate) else checkDcDelday = (false, result, modifiedDate)
    } catch {
      case e: Exception => log.error("failed to check deldates", e)
    }
    checkDcDelday
  }
  def check4DCDeldates(sqsEntity: OMFilterEntity): (Boolean, Date, Date) = {
    var checkDcDelday: (Boolean, Date, Date) = null
    try {
//      val selFLEnty = ms.getFilterEntity()
//      if (selFLEnty == None) ms.loadPageParams;
      val result = SCCommonUtil.calLeadtimeCorrDelDate(actualParamConfig.considerSunLeadtimeCorr, Some(actualParamConfig.corrLeadtimeBBXD), sqsEntity.delDayFrom)
      val modifiedDate = SCCommonUtil.calLeadtimeCorrDelDateForDC(sqsEntity.dcNo.toInt, sqsEntity.ordDay, sqsEntity.delDayFrom)
      //val isHoliday=realholidays.contains(result) ||(if(actualParamConfig.satIsDeliveryDay)false else DateUtil.isSaturday(result)) ||(if(actualParamConfig.sunIsDeliveryDay)false else DateUtil.isSunday(result)) 
      val isHoliday = saturdayCheck(result, sqsEntity.dcNo.toInt) || sundayCheck(result, sqsEntity.dcNo.toInt) || holidayCheck(result, sqsEntity.dcNo.toInt)
      if (isHoliday) checkDcDelday = (true, result, modifiedDate) else checkDcDelday = (false, result, modifiedDate)
    } catch {
      case e: Exception => log.error("failed to check deldates", e)
    }
    checkDcDelday
  }
  
   def showSaveFilterModal(target: AjaxRequestTarget, modal: MSModalWindow, sqsEntity: OMFilterEntity,submitParameters:PageParameters,flagDeldayChDelday:(Boolean,Date,Date),dcList:ListBuffer[OMXDDCDeldayHolidayEntity]=null) {   
     try{
     target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");  
     val lst:ListBuffer[OMXDDCDeldayHolidayEntity]= new ListBuffer[OMXDDCDeldayHolidayEntity]() 
    if (dcList !=null){
      lst.++=(dcList)
    }else{
        lst.+=(OMXDDCDeldayHolidayEntity(sqsEntity.dcNo.toInt,DateUtil.formatDate(flagDeldayChDelday._2),flagDeldayChDelday._3))
    }
    val modalpanel = new OMXDDCDeldayHolidayPanel(modal.getContentId, modal, lst.toList,sqsEntity, ms,submitParameters,target) 
     modal.setInitialHeight(350)
     modal.setInitialWidth(600)
     modal.setMinimalHeight(350)
     modal.setMinimalWidth(600)
    modal.setContent(modalpanel) 
    modal.setTitle(ms.getKeyVal("stockOrderTitle"))
    modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    modal.setAutoSize(true)
    modal.show(target)
     }catch{
       case e:Exception=>log.error("failed to  showSaveFilterModal",e)
     }
  } //end of showPromotionModal
  
  def saturdayCheck(date:Date):Boolean={  
    if(DateUtil.isSaturday(date)){  
      !actualParamConfig.satIsDeliveryDay
     } 
     else false
  }
  
  def sundayCheck(date:Date):Boolean={   
    if(DateUtil.isSunday(date)){
      !actualParamConfig.sunIsDeliveryDay
      }
      else false
  }
  
  def holidayCheck(date:Date):Boolean={   
   if (realholidays.contains(date)){
         if(actualParamConfig.noDeliveryOnHoliday) true
         else false
         }
   else false            
  }
  
  
  def check4SIdDeldates(result:Date): (Boolean, Date, Date) = {
    var checkSIdDelday: (Boolean, Date, Date) = null
    try {
      //val selFLEnty = ms.getFilterEntity()
      ms.isOrderSchemaBtnDis = true
      var isHoliday:Boolean = saturdayCheck(result) || sundayCheck(result) || holidayCheck(result)
      
      var modifiedDate= if(isHoliday) DateUtil.getNextDayDate(result) else result
      
      if(sundayCheck(modifiedDate))
        modifiedDate=DateUtil.getNextDayDate(modifiedDate)
        
      if(holidayCheck(modifiedDate))
        modifiedDate=DateUtil.getNextDayDate(modifiedDate)  
      
      if (isHoliday) checkSIdDelday = (true, result, modifiedDate) else checkSIdDelday = (false, result, modifiedDate)
    } catch {
      case e: Exception => log.error("failed to check deldates", e)
    }
    checkSIdDelday
  }   
   
   def showOmDelDayModal(target: AjaxRequestTarget, modal: MSModalWindow, sqsEntity: OMFilterEntity,flagDeldayChDelday:(Boolean,Date,Date)) {   
     try{
     target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");  
     val lst:ListBuffer[OMDeldayValidationEntity]= new ListBuffer[OMDeldayValidationEntity]() 
      lst.+=(OMDeldayValidationEntity(flagDeldayChDelday._2,flagDeldayChDelday._3))
     val modalpanel = new OMDeldayValidationPanel(modal.getContentId, modal, lst.toList,sqsEntity.ordDay,sqsEntity.delDayFrom, ms,target,this,sqsEntity,null,true,null) 
     modal.setInitialHeight(315)
     modal.setInitialWidth(520)
     modal.setMinimalHeight(315)
     modal.setMinimalWidth(520)
     modal.setContent(modalpanel) 
     modal.setTitle("Deliveryday's Info:")
     modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    modal.setAutoSize(true)
    modal.show(target)
     }catch{
       case e:Exception=>log.error("failed to showOmDelDayModal",e)
     }
  }
   
 // UFM-322: As a buyer i need to have in OM BBxD rush new process the possibility to validate the planned delivery day against the order scheme to avoid costs for additional/exceptional deliveries
  
  val osBtnwmc = MSWebMarkupContainer("osBtnwmc") (MSCompSettings(() => (filterEnty.isRushNew)))
  osBtnwmc.setOutputMarkupId(true)
  osBtnwmc.setOutputMarkupPlaceholderTag(true)
  typDcDateWmc.add(osBtnwmc)  
 
  var orderSchemaBtnDis = MSAjaxLink("orderSchemaBtnDis", doDisableFunc, doErrorFunc, osBtnwmc, toolTip = ms.getKeyVal("omorderSchemaBtn")) (MSCompSettings(() => ms.isOrderSchemaBtnDis , () => false))
  orderSchemaBtnDis.setOutputMarkupId(true)
  orderSchemaBtnDis.setOutputMarkupPlaceholderTag(true)
    
  var orderSchemaBtn = MSAjaxLink("orderSchemaBtn", doorderSchemaBtn, doErrorFunc, osBtnwmc, toolTip = ms.getKeyVal("omorderSchemaBtn"))(MSCompSettings(() =>  ms.isOrderSchemaBtnEnable , () => ms.isOrderSchemaBtnEnable))
  orderSchemaBtn.setOutputMarkupId(true)
  orderSchemaBtn.setOutputMarkupPlaceholderTag(true)    
 
  var orderSchemaBtnGreen = MSAjaxLink("orderSchemaBtnGreen", doDisableFunc, doErrorFunc, osBtnwmc, toolTip = ms.getKeyVal("omorderSchemaBtn")) (MSCompSettings(() =>  ms.isOrderSchemaBtnValDis , () => false))
  orderSchemaBtnGreen.setOutputMarkupId(true)
  orderSchemaBtnGreen.setOutputMarkupPlaceholderTag(true)

  var orderSchemaBtnRed = MSAjaxLink("orderSchemaBtnRed", doorderSchemaBtnVal, doErrorFunc, osBtnwmc, toolTip = ms.getKeyVal("omorderSchemaBtn")) (MSCompSettings(() => ms.isOrderSchemaBtnValEnable, () => ms.isOrderSchemaBtnValEnable))
  orderSchemaBtnRed.setOutputMarkupId(true)
  orderSchemaBtnRed.setOutputMarkupPlaceholderTag(true)
  
  val doDisableFunc = (target: AjaxRequestTarget) => { log.debug("This link is disabled") }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }

  def doorderSchemaBtnVal = (target: AjaxRequestTarget) => {
    log.debug("Deliver Day calculation w.r.to OS is done and calculated date is displayed")
  }

  def doorderSchemaBtn = (target: AjaxRequestTarget) => {
    val projectId = (ms.assortNameIdMap.isDefinedAt(filterEnty.assortment)) match {
      case true  => ms.assortNameIdMap.get(filterEnty.assortment).get
      case false => 0
    }
    val deliveryDate = getOMfiltGlue.getOsDelday(filterEnty, projectId)
    delDay += (deliveryDate)
    delDay.isEmpty match {
      case true => ms.isOrderSchemaBtnValDis = true
      case false => {
        val isDelDayAvailable = delDay.contains(filterEnty.delDayFrom)
        isDelDayAvailable match {
          case true => ms.isOrderSchemaBtnValDis = true
          case false =>
            filterEnty.isOSChk = true
            val validateTuple = (false, filterEnty.delDayFrom, deliveryDate)
            showOmDelDayModal(target, modals, filterEnty, validateTuple)
            ms.isOrderSchemaBtnValEnable = true
            ms.isOrderSchemaBtnValDis = false
        }
      }
    }
    ms.isOrderSchemaBtnDis = false
    ms.isOrderSchemaBtnEnable = false
    target.add(ms.yellowPanel.modalpanel.osBtnwmc)
  } // end of doorderSchemaBtn
 
  
  def getAllStores = ms.allStores
    
   def onUpdateViewBasedOnOrderType(target: AjaxRequestTarget) {
      filterEnty.disOrdTyp match {
        case STOC_TYP_UI => { log.info(" STOC_TYP is selected ")
              filterEnty.isNewDist_=(false) 
              /* vStIdLbl_=(" "); filterEnty.selStId_=(" "); filterEnty.selStIdLi.clear() */
              doCriteriaOperations()
              /* target.add(ordTyeWmc) */ 
              target.add(typDcDateWmc); target.add(stIdCompWmc); target.add(stViewCompWmc); target.add(suppViewCompWmc); target.add(addlCriteriaWmc) }
        case STOC_DIST_TYP_UI => { log.info(" STOC_DIST_TYP is selected ")
              if(filterEnty.savedFilter!=null && !filterEnty.savedFilter.equals("") && rootSession.userPrefFilterEntity.omFilterMap!=null && rootSession.userPrefFilterEntity.omFilterMap.size > 0 && rootSession.userPrefFilterEntity.omFilterMap.contains(filterEnty.savedFilter))
                {
                val savedFilenty = rootSession.userPrefFilterEntity.omFilterMap.get(filterEnty.savedFilter)
                filterEnty.isNewDist_=(savedFilenty.isNewDist) 
                }
              else filterEnty.isNewDist_=(false)
              doCriteriaOperations()
              target.add(ordTyeWmc); target.add(typDcDateWmc); target.add(stIdCompWmc); target.add(stViewCompWmc); target.add(suppViewCompWmc); target.add(addlCriteriaWmc) }
        case RUSH_TYP_UI => { log.info(" RUSH_TYP is selected ")
              if(filterEnty.savedFilter!=null && !filterEnty.savedFilter.equals("") && rootSession.userPrefFilterEntity.omFilterMap!=null && rootSession.userPrefFilterEntity.omFilterMap.size > 0 && rootSession.userPrefFilterEntity.omFilterMap.contains(filterEnty.savedFilter))
                {
                val savedFilenty = rootSession.userPrefFilterEntity.omFilterMap.get(filterEnty.savedFilter)
                filterEnty.isNewDist_=(savedFilenty.isNewDist) 
                if(savedFilenty.isRushNew)filterEnty.dcNos_=(savedFilenty.dcNos)
                }
              else filterEnty.isNewDist_=(false)
              doCriteriaOperations()
              showSuppView_=(filterEnty.isNewDist)
              target.add(ordTyeWmc); target.add(typDcDateWmc); target.add(stIdCompWmc); target.add(stViewCompWmc); target.add(suppViewCompWmc); target.add(addlCriteriaWmc) }
        case BBXD_TYP_UI => { log.info(" BBXD_TYP is selected ")
               filterEnty.isNewDist_=(false) 
              doCriteriaOperations()
              target.add(ordTyeWmc); target.add(typDcDateWmc); target.add(stIdCompWmc); target.add(stViewCompWmc); target.add(suppViewCompWmc); target.add(addlCriteriaWmc)}
        case _ => log.error(" ****** Un supported type ******* ")
      }
    }
  
  def onUpdateAssortment(target: AjaxRequestTarget)
  {
       val assortList = assrtdbList.filter(elePuar => elePuar.puar == filterEnty.puar)
      buildFreshMap(assortList)
       var coniderGre1=RootApp.considerOnlyGRE(filterEnty.puar)
       var savedFilter:OMFilterEntity=null
       if(rootSession.userPrefFilterEntity != null && rootSession.userPrefFilterEntity.omFilterMap.size > 0 && rootSession.userPrefFilterEntity.omFilterMap.contains(filterEnty.savedFilter)){
        savedFilter= rootSession.userPrefFilterEntity.omFilterMap.get(filterEnty.savedFilter)
       } 
       
       if(coniderGre1==true){
           cotEnable=true
           if(savedFilter!=null) filterEnty.isrecievedOrders=savedFilter.isrecievedOrders else filterEnty.isrecievedOrders=true 
           
        }
      else
      {
       
          cotEnable=true
          if(savedFilter!=null) filterEnty.isrecievedOrders=savedFilter.isrecievedOrders else filterEnty.isrecievedOrders=false
          }
        target.add(isOrd)
      target.add(assortment)
    }
  
    def clearSelectedData(target: AjaxRequestTarget){
    
     filterEnty.disOrdTyp_=(STOC_TYP_UI)
            if (puarList != null && !puarList.isEmpty) filterEnty.puar_=(puarList.get(0))
            val assortList = assrtdbList.filter(elePuar => elePuar.puar == filterEnty.puar)
            if (assortList != null && !assortList.isEmpty) filterEnty.assortment_=(assortList.get(0).assrtName)

            filterEnty.supName_=("")
            filterEnty.supNo_=("")
            filterEnty.suppName_=("")
            filterEnty.suppNos=("")            
            filterEnty.ordNos_=("")
            filterEnty.subSysNr_=("")
            filterEnty.artNos = ("")
            filterEnty.artDesc = ("")
            filterEnty.merGroupId = ("")
            filterEnty.subSysNr = ("")
            filterEnty.selStId=""
            filterEnty.isPreferredSt=false
            filterEnty.isrecievedOrders =false
            filterEnty.isNewDist=false
            filterEnty.sgNr=""
            filterEnty.savedFilter=""
        onUpdateAssortment(target)
        puar.clearInput()
        assortment.clearInput()
        orderType.clearInput()
        multiDc.clearInput()
        dc.clearInput()
        isPreferSt.clearInput()
        artSelect.clearInput()
        target.add(puar)
        target.add(assortment)
        target.add(orderType)
        target.add(multiDc)
        target.add(dc)
        target.add(ordNos)
        target.add(artSelect)
        target.add(artSelectWmc)
        target.add(ordTyeWmc)
        target.add(typDcDateWmc)
        onUpdateViewBasedOnOrderType(target)
        target.add(suppName)
        target.add(suppNos)
        target.add(sgNr)
        target.add(subSysNo)
        target.add(artNos)
        target.add(artDesc)
        target.add(merchGrp)
        target.add(isOrd)
        target.add(storeID)
        target.add(isPreferSt)
        target.add(osBtnwmc)
  }
} // end of OMFilterPanel  class 
