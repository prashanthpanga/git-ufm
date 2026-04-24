package net.metrosystems.ufm.preorderingDistribution.comp

import net.metrosystems.ufm.preorderingDistribution.PreOrderingDistScreen
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.base.web.component.MSModalWindow
import org.apache.wicket.request.mapper.parameter.PageParameters
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.base.util.UFMLogger.log
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderSelFilterEntity
import org.apache.wicket.markup.html.form.Form
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.DropDownChoice
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior
import java.util.regex.Pattern
import scala.collection.JavaConversions._
import collection.JavaConversions._
import net.metrosystems.base.web.component.textfield.MSRichDateTextField
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderDistributionGlue
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.preorderingDistribution.entity.PreOrderStoreCapturingEntity
import net.metrosystems.base.web.RootAppConstants


class PreOrderFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: PreOrderingDistScreen) extends MSFilterPanel(id, modal) {

  /** Get the date format from the root session */
  val dateFormat = ms.rootSession.dateFormat
  val dtFormat = DateUtil.dateFormat
  
  var preOrderGlue = new PreOrderDistributionGlue()
  var buffer=ListBuffer[PreOrderStoreCapturingEntity]()

  val assrtNameList = ListBuffer[String]()
  val capturingPeriodList=ListBuffer[String]()
  val salesPeriodList =ListBuffer[String]()
  var salesDescriptionList =ListBuffer[String]()
  val statusList = ListBuffer(RootAppConstants.PREORDERSALESOPEN,RootAppConstants.PREORDERSALESCLOSE,RootAppConstants.PUBLISH,RootAppConstants.PREORDERCAPTUREOPEN,RootAppConstants.PREORDERCAPTURECLOSE)
  val preOrdIdList = ListBuffer[String]()
 

  val puarList = ListBuffer[Int]()
   /** Get the list of available Assortments  w.r.t user rights from the database */
  var assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  //assrtdbList=assrtdbList.filter(ele => (ele.assortType==0 || ele.assortType==1 || ele.assortType==3))
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)

  /** Prepare the PUAR List */
//  assrtdbList.map(a => puarList.append(a.puar))
  
  /** PUAR List preparation with respect to user role access */
  setPuarList()
  
  def setPuarList() = {
    /*val z = ms.screenPuarList.get("mainmenu_dsdordering").get.map(_.toInt)
    val r = rootSession.userAssortments.map(assortment => assortment.puar.toString).distinct*/
/*    val puars = ms.screenPuarList.get("menu_multi_supplier_assign") match {
      case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("menu_multi_supplier_assign").get)
      case None    => assrtdbList.map(assortment => assortment.puar.toString())
    }*/
    val puars =assrtdbList.map(assortment => assortment.puar.toString())
    puars.foreach { ele => puarList += ele.toInt }
  }
  
   
  /** Get the page parameters */
  
  var prmPuar = inputParams.get("paramPUAR").toString()
  var prmAssortment = inputParams.get("paramAssortment").toString()
  var paramSalesPeriod = inputParams.get("paramSalesPeriod").toString()
  var paramCapturePeriod = inputParams.get("paramCapturePeriod").toString()
  var paramSalesDesc = inputParams.get("paramSalesDesc").toString()
  var paramStatus = inputParams.get("paramStatus").toString()
  var paramDefId = inputParams.get("paramDefId").toString()
  
     
  var filterEnty = PreOrderSelFilterEntity(Option(prmPuar).getOrElse("0").toInt, prmAssortment,paramSalesPeriod,paramCapturePeriod, paramSalesDesc,paramStatus,paramDefId)
   val eksgID = ms.preOrderGlue.getEksgId(filterEnty.puar)
   filterEnty.eksg=eksgID

   val assortmentList = assrtdbList.filter(elePuar => elePuar.puar == Option(prmPuar).getOrElse("0").toInt)
   
   
   
     if (inputParams.get("isFromFilter").toBoolean == true) {
     buffer = ms.preOrderGlue.getDescriptionAndCapturingPeriod(filterEnty, true)
    
  } else {
     buffer = ms.preOrderGlue.getDescriptionAndCapturingPeriod(filterEnty)
    
  }
  
  val descriptionAndPeriodList = getDescriptionAndPeriodList(buffer)
    capturingPeriodList ++= descriptionAndPeriodList._1.distinct
    salesPeriodList ++= descriptionAndPeriodList._2.distinct
    salesDescriptionList ++= descriptionAndPeriodList._3.distinct.sorted
    preOrdIdList++= descriptionAndPeriodList._4.distinct.sorted
   
   def getAssortID(proName:String):String={
    var proID="0"
    assortmentList.foreach ( ele => if(ele.assrtName.equals(proName)) proID=ele.projektID.toString )
    
    proID
  }
  if (assortmentList.size > 0) buildFreshMap(assortmentList)
  
   
  
 
 // val buffer = ms.preOrderGlue.getDescriptionAndCapturingPeriod(filterEnty,filterEnty.eksg,)
  
 def buildFreshData(target: AjaxRequestTarget, typeOfOnchange: String) = {
    try {
      val isFrom = typeOfOnchange match {
        case "PUAR"  => true
        case _              => false
      }

      val buffer = ms.preOrderGlue.getDescriptionAndCapturingPeriod(filterEnty, isFrom)
      val descriptionAndPeriodList = getDescriptionAndPeriodList(buffer)
      typeOfOnchange match {
        case "SP" => {
          preOrdIdList.clear()
          preOrdIdList ++= descriptionAndPeriodList._4
          salesDescriptionList.clear()
          salesDescriptionList ++= descriptionAndPeriodList._3
          
          target.add(descriptionCmp)
          target.add(paramDefIdCmp)
       }
        case "CP" => {
          salesPeriodList.clear()
          salesPeriodList ++= descriptionAndPeriodList._2.distinct
          salesDescriptionList.clear()
          salesDescriptionList ++= descriptionAndPeriodList._3
          preOrdIdList.clear()
          preOrdIdList ++= descriptionAndPeriodList._4
          
          target.add(salesPeriodCmp)
          target.add(descriptionCmp)
          target.add(paramDefIdCmp)
        }
        case "DESC" => //nothing
        case "ID" => {
         
          if(!descriptionAndPeriodList._1.isEmpty) filterEnty.capturingPeriod_=(descriptionAndPeriodList._1.distinct.get(0))
          
          salesPeriodList.clear()
          salesPeriodList ++= descriptionAndPeriodList._2.distinct
          salesDescriptionList.clear()
          salesDescriptionList ++= descriptionAndPeriodList._3
          preOrdIdList.clear()
          preOrdIdList ++= descriptionAndPeriodList._4
          target.add(capturePeriodCmp)
          target.add(salesPeriodCmp)
          target.add(descriptionCmp)
          target.add(paramDefIdCmp)
        }
        case _ => {
          
          capturingPeriodList.clear()
          capturingPeriodList ++= descriptionAndPeriodList._1.distinct
          salesPeriodList.clear()
          salesPeriodList ++= descriptionAndPeriodList._2.distinct
          salesDescriptionList.clear()
          salesDescriptionList ++= descriptionAndPeriodList._3
          preOrdIdList.clear()
          preOrdIdList ++= descriptionAndPeriodList._4
          target.add(capturePeriodCmp)
          target.add(salesPeriodCmp)
          target.add(descriptionCmp)
          target.add(paramDefIdCmp)
        }
      }
    } catch {
      case ex: Exception => log.info("data refreshing failed:", ex)
    }
  }
  
  
  def getDescriptionAndPeriodList(listBuffer: ListBuffer[PreOrderStoreCapturingEntity]): (ListBuffer[String], ListBuffer[String],ListBuffer[String],ListBuffer[String]) = {
    var captureDateList = ListBuffer[String]()
    var salesDateList = ListBuffer[String]()
    var salesDescriptionList = ListBuffer[String]()
    var preOrdIdList =ListBuffer[String]()
    val literal = (preOrderStoreCapEnty: PreOrderStoreCapturingEntity) => {
      
      val captureDate = dtFormat.format(preOrderStoreCapEnty.captureFrom) + " - " + dtFormat.format(preOrderStoreCapEnty.captureTo)
      val salesPeriodDate = dtFormat.format(preOrderStoreCapEnty.salesPeriodFrom) + " - " + dtFormat.format(preOrderStoreCapEnty.salesPeriodTo)
      val salesDesc = preOrderStoreCapEnty.salesDescription
      val perOrdId = preOrderStoreCapEnty.defId
      ( captureDate,salesPeriodDate, salesDesc,perOrdId)
    }
    val partionedBufffer = listBuffer.partition { ele => ele.captureFrom.after(DateUtil.getPriviousDayDate(new Date())) }
    val currentAndFutureEnty = partionedBufffer._1.sortWith((a, b) => a.captureFrom.before(b.captureFrom))
    val historyEnty = partionedBufffer._2.sortWith((a, b) => a.captureFrom.after(b.captureFrom))
    val lb = currentAndFutureEnty ++ historyEnty
    //.sortWith((a, b) => a.captureFrom.after(b.captureFrom))
    lb.map(literal).foreach(ele => {
      captureDateList += ele._1
      salesDateList += ele._2
      salesDescriptionList += ele._3
      preOrdIdList+= ele._4.toString()
    })
    (captureDateList, salesDateList, salesDescriptionList,preOrdIdList.sorted)
  }
  
   /**
  *  Get the assortment for the selected puar
  */
  def buildFreshMap(filterDataList: List[AssortmentEntity]) = {
    assrtNameList.clear()
    assrtNameList+= " "
    for (le <- filterDataList) {
      assrtNameList += le.assrtName
    } //end of for loop 
       
  } //end of buildFreshMap 
  
  /**
   * Create Form component and all other components
   * to the form
   */
  val form = new Form("form")
  form.setOutputMarkupId(true)
  add(form)
 
  var puar = new DropDownChoice("puar", VarModel(filterEnty.puar, filterEnty.puar_=), puarList.distinct.toList)
  puar.setOutputMarkupId(true)
  //puar.setOutputMarkupPlaceholderTag(true)
  puar.setNullValid(false)
  f7FocusComp = puar
  form.add(puar)
  puar.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      val eksgID = ms.preOrderGlue.getEksgId(filterEnty.puar)
      filterEnty.eksg = eksgID
      val assortList = assrtdbList.filter(elePuar => elePuar.puar == filterEnty.puar)
      buildFreshMap(assortList)
      buildFreshData(target, "PUAR")

      target.add(assortment)
      target.add(salesPeriodCmp)
      target.add(capturePeriodCmp)
      target.add(descriptionCmp)
      target.add(preStatusCmp)
      target.add(paramDefIdCmp)

    }
   })
   
  assrtNameList.toList
  var assortment = new DropDownChoice("assortment", VarModel(filterEnty.assortment, filterEnty.assortment_=),assrtNameList)
  assortment.setOutputMarkupId(true)
  assortment.setNullValid(false)
  form.add(assortment)
  assortment.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
    }
   })
 
     val salesPeriodCmp = new DropDownChoice("spCombo", VarModel(filterEnty.salesPeriod, filterEnty.salesPeriod_=), salesPeriodList)
  salesPeriodCmp.setOutputMarkupId(true)
  salesPeriodCmp.setNullValid(true)
  form.add(salesPeriodCmp)
  
  val capturePeriodCmp = new DropDownChoice("cpCombo", VarModel(filterEnty.capturePeriod, filterEnty.capturePeriod_=), capturingPeriodList)
  capturePeriodCmp.setOutputMarkupId(true)
  capturePeriodCmp.setNullValid(true)
  form.add(capturePeriodCmp)

  val descriptionCmp = new DropDownChoice("desciptionCombo", VarModel(filterEnty.salesDesc, filterEnty.salesDesc_=), salesDescriptionList)
  descriptionCmp.setOutputMarkupId(true)
  descriptionCmp.setNullValid(true)
  form.add(descriptionCmp)
  
  val preStatusCmp = new DropDownChoice("statusCombo", VarModel(filterEnty.status, filterEnty.status_=), statusList)
  preStatusCmp.setOutputMarkupId(true)
  preStatusCmp.setNullValid(true)
  form.add(preStatusCmp)

  val paramDefIdCmp = new DropDownChoice("IDCombo", VarModel(filterEnty.defId, filterEnty.defId_=), preOrdIdList)
  paramDefIdCmp.setOutputMarkupId(true)
  paramDefIdCmp.setNullValid(true)
  form.add(paramDefIdCmp)

 
  /**
   *  On change event on capturePeriodCmp field
   */
  capturePeriodCmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      filterEnty.salesPeriod_=("")
      filterEnty.salesDesc=("")
      filterEnty.defId=("")      
      buildFreshData(target, "CP")
    }
  })

  /**
   *  On change event on salesPeriodCmp field
   */
  salesPeriodCmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      filterEnty.capturePeriod_=("")
      filterEnty.salesDesc=("")
      filterEnty.defId=("")
      buildFreshData(target, "SP")
    }
  })

  /**
   *  On change event on descriptionCmp field
   */
  descriptionCmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      buildFreshData(target, "DESC")
    }
  })
  
   preStatusCmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      buildFreshData(target, "")
    }
  })

  paramDefIdCmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      buildFreshData(target, "ID")
    }
  })
 

  
 
   var isFromOK = false
  /** OK button of a dialog */
  var okSubmitLink = MSAjaxSubmitLink("ok", form,
    // if no Values are transfered, check if form processing was done - 
    // and have in Mind that F7/F8 use AJAX  (no form processing by default!) 
    (target: AjaxRequestTarget, form: Form[_]) => {
       var sbRes = isValidFilterCriteria(filterEnty)
      if(sbRes==null){
        isFromOK = true
        onExecute(target)
      } else {
        ms.showErrorMsg(sbRes.toString(), target)
      }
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
  
 
  
  /**
   * To check whether the given filter criteria is valid or not
   */
  def isValidFilterCriteria(fltrEnty: PreOrderSelFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    ((filterEnty.capturingPeriod != null && !filterEnty.capturingPeriod.isEmpty())
      || (filterEnty.salesPeriod != null && !filterEnty.salesPeriod.isEmpty())
      || (filterEnty.salesDescription != null && !filterEnty.salesDescription.isEmpty()) 
      || (filterEnty._status != null && !filterEnty._status.isEmpty())
      || (filterEnty._defId != null && !filterEnty._defId.isEmpty())) match {
        case true  => //Nothing
        case false => sb = new StringBuffer(ms.getKeyVal("anyOneMustbeSelected"))
      }
    sb
  }
  
   /**
   * Start Form processing via Ajax ... .
   * be sure that all FormComponents are already added to the form!!!
   */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onkeyup");
    /*
  * Start Form processing via Ajax ... . 
  * be sure that all FormComponents are already added to the form!!! 
  */
  AjaxFormValidatingBehavior.addToAllFormComponents(form, "onchange");
  /** onExecute called when F8 is pressed*/
  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")
  doOnExecute(target)
  } //end of onExecute  

  def doOnExecute = (target: AjaxRequestTarget) => {
    log.trace("called doOnExecute")
    /** if F8 shall be limited to execute only when modal is shown ... */
    if (modal.isShown()) {
      log.debug("called F8 with modal ...")
      try {
        doRespond(target)
        log.info("...called doRespond")
      } catch {
        case e: Exception => log.error("Unable to set the selected values in filter:" ,e);
      } //end of try.
    } else {
      log.debug("called F8, but no modal.shown ...")
    } //end of model visibility check.
  } //end of doOnExecute

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
   // filterEnty = ms.tempFltrEnty
    target.add(getPage())
    modal.close(target)
  } //end of onAbort
  
  
  def doRespond(target: AjaxRequestTarget) = {
    log.info("...called doRespond")
    var submitParameters: PageParameters = new PageParameters
    submitParameters.set("paramPUAR",filterEnty.puar)
    submitParameters.set("paramAssortment", if (filterEnty.assortment == null) "" else filterEnty.assortment)
    submitParameters.set("paramSalesPeriod", if (filterEnty.salesPeriod == null) "" else filterEnty.salesPeriod)
    submitParameters.set("paramCapturePeriod", if (filterEnty.capturePeriod == null) "" else filterEnty.capturePeriod)
    
    submitParameters.set("paramSalesDesc", if (filterEnty.salesDesc == null) "" else filterEnty.salesDesc)
    submitParameters.set("paramEksg", filterEnty.eksg)
    
    submitParameters.set("paramProjId",  getAssortID(filterEnty.assortment))
    submitParameters.set("paramStatus", if (filterEnty._status == null) "" else filterEnty._status)
    submitParameters.set("paramDefId", if (filterEnty._defId == null) "" else filterEnty._defId)
    
    
   
       //To differentiate whether it is from main screen or from filter 
    submitParameters.set("isFromFilter", "true")
    log.info("submitparameter for PreOrderFilterPanel: " + submitParameters)
    ms.yellowPanel.isModalEnabled = false
    target.add(ms.getYellowPanel.modalpanel)
    val url = urlFor(classOf[PreOrderingDistScreen], submitParameters)
    target.appendJavaScript("window.location='" + url + "';")            
  }
  

/*  override def onInitialize() {
    super.onInitialize()
    ms.tempFltrEnty = PreOrderSelFilterEntity(Option(prmPuar).getOrElse("0").toInt, prmAssortment,paramSalesPeriod,paramCapturePeriod, paramSalesDesc)

}*/
}