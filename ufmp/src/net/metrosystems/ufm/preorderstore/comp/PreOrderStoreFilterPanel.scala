package net.metrosystems.ufm.preorderstore.comp

import scala.annotation.tailrec
import scala.collection.JavaConversions._
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.dropdown.MSDropDownChoice
import net.metrosystems.base.web.component.panel.MSFilterPanel
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import net.metrosystems.ufm.preorderstore.PreOrderStoreScreen
import scala.collection.immutable.HashMap
import net.metrosystems.base.web.session.RootSession
import scala.collection.immutable.ListMap
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.base.web.component.link.MSAjaxLink
import java.sql.ResultSet
import java.sql.SQLException
import net.metrosystems.base.web.RootApp
import java.sql.ResultSet
import java.sql.SQLException
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreFilterEntity
import java.util.Date
import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreCapturingEntity
import net.metrosystems.base.util.DateUtil
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.markup.html.form.DropDownChoice
import org.apache.wicket.markup.html.basic.Label
import net.metrosystems.base.web.RootAppConstants
import org.apache.wicket.ajax.form.AjaxFormValidatingBehavior

class PreOrderStoreFilterPanel(id: String, modal: MSModalWindow, inputParams: PageParameters, ms: PreOrderStoreScreen) extends MSFilterPanel(id, modal) {

  val puarList: ListBuffer[Int] = ListBuffer[Int]()
  val capturingPeriodList = ListBuffer[String]()
  val salesPeriodList = ListBuffer[String]()
  val salesDescriptionList = ListBuffer[String]()
  val buffer: ListBuffer[PreOrderStoreCapturingEntity] = ListBuffer[PreOrderStoreCapturingEntity]()
  val rootSession = getSession().asInstanceOf[RootSession]

  /** Get the list of available Assortments  w.r.t user rights from the database */
  val assrtdbList: List[AssortmentEntity] = ms.rootSession.userAssortments
  log.debug("List of Assortments:assrtdbList...:" + assrtdbList)
  val projNameList = buildFreshAssortMap(assrtdbList)

  setPuarList(ms.screenPuarList.get("mainmenu_pricestoregroup"), assrtdbList).foreach(ele => puarList += ele.toInt)

  def setPuarList(listBuffer: Option[ListBuffer[String]], assortmnetList: List[AssortmentEntity]): List[String] = listBuffer match {
    case Some(x) => assrtdbList.map(assortment => assortment.puar.toString()).distinct.intersect(ms.screenPuarList.get("mainmenu_pricestoregroup").get)
    case None    => assrtdbList.map(assortment => assortment.puar.toString())
  }

  def buildFreshAssortMap(list: List[AssortmentEntity]): ListBuffer[String] = {
    val puarList = ListBuffer[String]()
    @tailrec
    def assortList(list: List[AssortmentEntity], puarList: ListBuffer[String]): ListBuffer[String] = list match {
      case List()  => puarList
      case x :: xs => assortList(xs, puarList += x.assrtName)
    }
    assortList(list, puarList)
  }

  val sidList = getSidList(ListMap(rootSession.userStoresInfo.toSeq.sortBy(_._1).reverse: _*))

  def getSidList(storeInfo: ListMap[Int, String]): ListBuffer[String] = {
    var sidList = ListBuffer[String]()
   val a = storeInfo.toList.sortWith((a, b) => a._1 < b._1).map(a => sidList.+=((a._1.toString) + " - " + (a._2)).toString)
    sidList
  }

  val puar = inputParams.getValues("paramPUAR").head.toString()
  val projektID = inputParams.getValues("pid").head.toString() match {
    case res if (res != null && !res.trim().equals("")) => res
    case _ => "0"
  }
  val projectName = inputParams.getValues("paramProName").head.toString()
  val paramSID = inputParams.get("paramSID").toString()
  val paramCapturePeriod = inputParams.get("paramCapturePeriod").toString()
  val paramSalesPeriod = inputParams.get("paramSalesPeriod").toString()
  val paramSalesDesc = inputParams.get("paramSalesDesc").toString()
  val preOrderStoreFilterEnty = PreOrderStoreFilterEntity(projektID.toInt, projectName, puar.toInt, paramSID, paramCapturePeriod, paramSalesPeriod, paramSalesDesc)
  
  lazy val stMDMap = RootApp.proxyMD.getStoreInfoMap().values.map { st => (st.stNr, st.stHierLfd) } toMap
  lazy val eksgId = getEksgId(puar.toInt)
  
  val hier_lfd = stMDMap.isDefinedAt(sidList.head.split("-")(0).trim.toInt) match {
    case true => stMDMap.get(sidList.head.split("-")(0).trim.toInt).get
    case false => 0
  }
 
  val dtFormat = DateUtil.dateFormat

  (inputParams.get("isFromFilter").toBoolean == true) match {
    case true =>
      if (buffer.isEmpty)
      buffer ++= ms.getPreOrderStoreGlue().getDescriptionAndCapturingPeriod(preOrderStoreFilterEnty, eksgId, hier_lfd, true)
    case false =>
      if (buffer.isEmpty) 
      buffer ++= ms.getPreOrderStoreGlue().getDescriptionAndCapturingPeriod(preOrderStoreFilterEnty, eksgId, hier_lfd)
  }

    val descriptionAndPeriodList = getDescriptionAndPeriodList(buffer)
    capturingPeriodList ++= descriptionAndPeriodList._1.distinct
    salesPeriodList ++= descriptionAndPeriodList._2.distinct
    salesDescriptionList ++= descriptionAndPeriodList._3.distinct.sorted
  def getDescriptionAndPeriodList(listBuffer: ListBuffer[PreOrderStoreCapturingEntity]): (ListBuffer[String], ListBuffer[String], ListBuffer[String]) = {
    var captureDateList = ListBuffer[String]()
    var salesDateList = ListBuffer[String]()
    var salesDescriptionList = ListBuffer[String]()
    val literal = (preOrderStoreCapEnty: PreOrderStoreCapturingEntity) => {
      val captureDate = dtFormat.format(preOrderStoreCapEnty.captureFrom) + " - " + dtFormat.format(preOrderStoreCapEnty.captureTo)
      val salesPeriodDate = dtFormat.format(preOrderStoreCapEnty.salesPeriodFrom) + " - " + dtFormat.format(preOrderStoreCapEnty.salesPeriodTo)
      val salesDesc = preOrderStoreCapEnty.salesDescription
      (captureDate, salesPeriodDate, salesDesc)
    }
    val partionedBufffer = listBuffer.partition { ele => ele.captureFrom.after(DateUtil.getPriviousDayDate(new Date())) }
    val currentAndFutureEnty = partionedBufffer._1.sortWith((a, b) => a.captureFrom.before(b.captureFrom))
    val historyEnty = partionedBufffer._2.sortWith((a, b) => a.captureFrom.after(b.captureFrom))
    val lb = currentAndFutureEnty ++ historyEnty
    lb.map(literal).foreach(ele => {
      captureDateList += ele._1
      salesDateList += ele._2
      salesDescriptionList += ele._3
    })
    (captureDateList, salesDateList, salesDescriptionList)
  }
  
  /**
   * Create Form component and all other components
   * to the form
   */

  val form = new Form("filterform")
  form.setOutputMarkupId(true)
  form.setOutputMarkupPlaceholderTag(true)
  add(form)
  
   val puarcmp = new DropDownChoice("puarCombo", VarModel(preOrderStoreFilterEnty.puar, preOrderStoreFilterEnty.puar_=), puarList.distinct)
  puarcmp.setOutputMarkupId(true)
  puarcmp.setNullValid(false)
  form.add(puarcmp)
  
   val sidCmp = MSDropDownChoice("sidCombo", VarModel(preOrderStoreFilterEnty.sid, preOrderStoreFilterEnty.sid_=), sidList.toList, form)
  sidCmp.setOutputMarkupId(true)
  sidCmp.setNullValid(false)
  form add sidCmp
  
  val capturePeriodCmp = new DropDownChoice("cpCombo", VarModel(preOrderStoreFilterEnty.capturingPeriod, preOrderStoreFilterEnty.capturingPeriod_=), capturingPeriodList)
  capturePeriodCmp.setOutputMarkupId(true)
  capturePeriodCmp.setNullValid(true)
  form.add(capturePeriodCmp)

  val salesPeriodCmp = new DropDownChoice("spCombo", VarModel(preOrderStoreFilterEnty.salesPeriod, preOrderStoreFilterEnty.salesPeriod_=), salesPeriodList)
  salesPeriodCmp.setOutputMarkupId(true)
  salesPeriodCmp.setNullValid(true)
  form.add(salesPeriodCmp)

  val descriptionCmp = new DropDownChoice("desciptionCombo", VarModel(preOrderStoreFilterEnty.salesDescription, preOrderStoreFilterEnty.salesDescription_=), salesDescriptionList)
  descriptionCmp.setOutputMarkupId(true)
  descriptionCmp.setNullValid(true)
  form.add(descriptionCmp)

  def buildFreshData(target: AjaxRequestTarget, typeOfOnchange: String) = {
    try {
      val eksgId = getEksgId(preOrderStoreFilterEnty.puar)
      val key = preOrderStoreFilterEnty.sid.split("-")(0).trim() match {
        case null | "" if (sidList.nonEmpty) => sidList.head.split("-")(0).trim().toInt
        case _                               => preOrderStoreFilterEnty.sid.split("-")(0).trim().toInt
      }
      val hier_lfd = stMDMap.isDefinedAt(key) match {
        case true => stMDMap(key)
        case false =>
          0
      }

      val isFrom = typeOfOnchange match {
        case "PUAR" | "SID" => true
        case _              => false
      }

      val buffer = ms.getPreOrderStoreGlue().getDescriptionAndCapturingPeriod(preOrderStoreFilterEnty, eksgId, hier_lfd, isFrom)
      val descriptionAndPeriodList = getDescriptionAndPeriodList(buffer)
      typeOfOnchange match {
        case "SP" => {
          salesDescriptionList.clear()
          salesDescriptionList ++= descriptionAndPeriodList._3.distinct
          //target.add(capturePeriodCmp)
          target.add(descriptionCmp)
        }
        case "CP" => {
          salesPeriodList.clear()
          salesPeriodList ++= descriptionAndPeriodList._2.distinct
          salesDescriptionList.clear()
          salesDescriptionList ++= descriptionAndPeriodList._3.distinct
          target.add(salesPeriodCmp)
          target.add(descriptionCmp)
        }
        case "DESC" => //Nothing
        case _ => {
          capturingPeriodList.clear
          capturingPeriodList ++= descriptionAndPeriodList._1.distinct
          salesPeriodList.clear()
          salesPeriodList ++= descriptionAndPeriodList._2.distinct
          salesDescriptionList.clear()
          salesDescriptionList ++= descriptionAndPeriodList._3.distinct
          target.add(capturePeriodCmp)
          target.add(salesPeriodCmp)
          target.add(descriptionCmp)
        }
      }
    } catch {
      case ex: Exception => log.info("data refreshing failed:", ex)
    }
  }

  /**
   *  On change event on puarcmp field
   */
  puarcmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      buildFreshData(target, "PUAR")
    }
  })

   /**
   *  On change event on sidCmp field
   */
  sidCmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      buildFreshData(target, "SID")
    }
  })

  
  /**
   *  On change event on capturePeriodCmp field
   */
  capturePeriodCmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      preOrderStoreFilterEnty.salesPeriod_=("")
      preOrderStoreFilterEnty.salesDescription_=("")
      buildFreshData(target, "CP")
    }
  })

  /**
   *  On change event on salesPeriodCmp field
   */
  salesPeriodCmp.add(new AjaxFormComponentUpdatingBehavior("onchange") {
    override def onUpdate(target: AjaxRequestTarget) {
      preOrderStoreFilterEnty.capturingPeriod_=("")
      preOrderStoreFilterEnty.salesDescription_=("")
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

  /** OK button of a dialog */
  val okSubmitLink = MSAjaxSubmitLink("ok", form,
    /**
     *  if no Values are transfered, check if form processing was done
     * and have in Mind that F7/F8 use AJAX  (no form processing by default!)
     */
    (target: AjaxRequestTarget, form: Form[_]) => {
      var isFormOk = false
      val result = ms.validation.isValidFilterCriteria(preOrderStoreFilterEnty)
      if (result == null) onExecute(target)
      else { ms.showErrorMsg(result.toString, target) }
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  form.add(okSubmitLink)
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
  def onExecute = (target: AjaxRequestTarget) => {
    log.trace("called onExecute")

    doOnExecute(target)

  } //end of onExecute

  def doOnExecute(target: AjaxRequestTarget) {
    // if F8 shall be limited to execute only when modal is shown ...    
    if (modal.isShown()) {
      val submitParameters: PageParameters = new PageParameters()
      submitParameters.set("paramPUAR", preOrderStoreFilterEnty.puar)
      submitParameters.set("pid", projektID.toInt)
      submitParameters.set("paramProName", projectName)
      submitParameters.set("paramSID", preOrderStoreFilterEnty.sid)
      submitParameters.set("paramCapturePeriod", preOrderStoreFilterEnty.capturingPeriod)
      submitParameters.set("paramSalesPeriod", preOrderStoreFilterEnty.salesPeriod)
      submitParameters.set("paramSalesDesc", preOrderStoreFilterEnty.salesDescription)
      submitParameters.set("tranBegin", RootAppConstants.TRANS_BEGIN)
      submitParameters.set("tranEnd", RootAppConstants.TRANS_END)
      submitParameters.set("isFromFilter", "true")
      ms.yellowPanel.isModalEnabled = false
      target.add(ms.yellowPanel.modalpanel)
      val url = urlFor(classOf[PreOrderStoreScreen], submitParameters)
      target.appendJavaScript("window.location='" + url + "';")
    } else { log.debug("called F8, but no modal.shown ...") }

  } // end of doOnExecute

  def doRespond(target: AjaxRequestTarget) {

  }

  /** Cancel button of a dialog */
  val lnk = MSAjaxLink("cancel",
    (target: AjaxRequestTarget) => {
      onAbort(target)
    },
    (target: AjaxRequestTarget) => {
      onAbort(target)
    })
  form.add(lnk)


  /**Get EksgId by using puar */
  def getEksgId(puar: Int): Int = {
    val con = RootApp.datasource.getConnection
    val pStmt = con.prepareStatement("select eksg_xd_id from zb_eksg_xd where eksg = ?")
    var rs: ResultSet = null
    var eksgId = 0
    try {
      log.debug("getEksgId() : select eksg_xd_id from zb_eksg_xd where eksg =?")
      pStmt.setInt(1, puar)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        eksgId = rs.getInt("eksg_xd_id")
      } //end of while  
    } catch {
      case sqlE: SQLException => {
        log.error("getEksgId() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close
    } //end of finally
    eksgId
  } //end of getEksgId

  /**
   * Will respond for dialog abort.
   */
  def onAbort = (target: AjaxRequestTarget) => {
    log.trace("...called onAbort")
    target.add(getPage())
    modal.close(target)
  } //end of onAbort

}