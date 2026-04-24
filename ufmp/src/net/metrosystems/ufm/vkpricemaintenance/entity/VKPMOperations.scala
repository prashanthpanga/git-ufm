package net.metrosystems.ufm.vkpricemaintenance

import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.storegroup.STGScreen
import org.apache.wicket.request.mapper.parameter.PageParameters
import net.metrosystems.base.web.RootAppConstants
import scala.collection.mutable.ListBuffer
import com.google.gson.GsonBuilder
import net.metrosystems.base.web.RootApp
import org.apache.http.impl.client.DefaultHttpClient
import org.apache.http.client.methods.HttpPost
import org.apache.http.entity.StringEntity
import org.apache.http.util.EntityUtils
import org.apache.http.entity.ContentType
import com.google.gson.Gson
import org.apache.http.client.methods.HttpPut
import java.nio.charset.Charset
import java.nio.ByteBuffer
import org.apache.http.entity.ByteArrayEntity
import com.google.gson.GsonBuilder
import org.apache.http.impl.client.BasicCredentialsProvider
import org.apache.http.auth.AuthScope
import org.apache.http.auth.UsernamePasswordCredentials
import scala.collection.JavaConversions._
import org.apache.http.impl.client.HttpClientBuilder
import org.apache.http.client.methods.HttpPatch
import net.metrosystems.ufm.vkpricemaintenance.entity.VKPMStoreEntity
import java.util.Date
import net.metrosystems.base.util.DateUtil
import java.text.SimpleDateFormat
import scala.collection.mutable.ArrayBuffer
import net.metrosystems.ufm.common.calc.ArtVarGeb
import org.apache.http.client.methods.HttpGet
import org.apache.http.impl.client.BasicResponseHandler
import net.metrosystems.ufm.supplierassignment.SAScreen
import net.metrosystems.ufm.stockassignment.StockAssignmentScreen

@serializable
class VKPMOperations(ms: VKPMScreen) {

  /** Responds to the button panel Save button action */
  def doSave(target: AjaxRequestTarget): Unit = {
    log.info("VK Price doSave() called......")
    ms.removeMsg(target)
    try {
      val saveList = ms.vkpmArtPanel.masterList.flatMap(_.dcList).filter(_.changeType == StateChangeType.UPDATE)
      ms.getVKPMGlue().savePriceInfo(saveList) match {
        case 1 =>
          ms.showInfoMsg("Price details saved successfully", target); doArtRefresh(target)
        case _ =>
      }

    } catch {
      case e: Exception => {
        log.error(" doSave() save failed , reason:", e)
        ms.showErrorMsg("Save Operation Aborted " + e, target)
      }
    }

  }
  /** Responds to the button panel Refresh button action */
  def doArtRefresh(target: AjaxRequestTarget): Unit = {
    log.debug("Start art refresh")
    ms.removeMsg(target)
    try {
     val artList = ms.getVKPMGlue().getVKPMArtList()
      if(artList.flatMap(_.dcList).flatMap(_.storeList).filter(_.status == RootAppConstants.STATUS_NEW).size > 0) ms.buttonPanel.enableExportStatus = true
      else ms.buttonPanel.enableExportStatus = false
      ms.vkpmArtPanel.masterList.clear
      ms.vkpmArtPanel.masterList.++=(artList.sortBy(ele => (ele.artNr, ele.varNr, ele.vkGebiNr)))
      ms.vkpmArtPanel.isAllSelected = false
      ms.buttonPanel.enableResendStatus = false
      target add ms.vkpmArtPanel.mainwmc
      ms.buttonPanel.enableSaveStatus = false
      target add  ms.buttonPanel.artWmc

    } catch {
      case e: Exception => {
        log.error("doArtRefresh() Refresh failed , reason:", e)
        ms.showErrorMsg("Refresh Operation Aborted " + e, target)
      }
    }
  }
  /** Responds to the button panel Export button action */

  def doExport1(target: AjaxRequestTarget): Unit = {
    log.info("VK Price doExport() called......")
    try {
      val dateTimewithSesFormat = new SimpleDateFormat("dd.MM.yyyyHH:mm:ss")
      val date = dateTimewithSesFormat.format(new Date())
      val dcList = ms.vkpmArtPanel.masterList.flatMap(_.dcList).filter(_.changeType == StateChangeType.UPDATE)
      if (dcList.size > 0) ms.getVKPMGlue().savePriceInfo(dcList)
      val storeList = ms.getVKPMGlue.getVKPMArtList().flatMap(_.dcList).flatMap(_.storeList).filter(ele => ele.status == RootAppConstants.NEW || ele.changeType == StateChangeType.UPDATE)
      if (storeList.size > 0) {
        storeList.sliding(25, 25).foreach { ele => { doWebExport(ele, date) } }
        ms.getVKPMGlue().updateStatusAndKeyForStore(storeList, date)
        println(storeList)
        doArtRefresh(target)
      }

    } catch {
      case e: Exception => {
        log.error("doExport() Export failed , reason:", e)
        ms.showErrorMsg("Export Operation Aborted " + e, target)
      }
    }

  }
  
  def doResend(target: AjaxRequestTarget): Unit = {
    log.debug("start VK Price Resend clicked")
  }

  /**
   *  Show Store group screen
   */

  def doShowStoreGroup(target: AjaxRequestTarget) = {
    log.debug("Storegroup from VKPMScreen")
    var submitPageParams: PageParameters = new PageParameters
    submitPageParams.set("paramPUAR", ms.selFLEnty.puar)
    submitPageParams.set("paramProName", ms.selFLEnty.assrtName)
    submitPageParams.set("pid", ms.selFLEnty.projektID)
    submitPageParams.set("paramOrderType","Price")
    submitPageParams.set("isVKFromfilter", true)
    submitPageParams.set("isFromFilter", false)
    /* Open the Storegroup screen */
    ms.setResponsePage(classOf[STGScreen], ms.pageParameters.mergeWith(submitPageParams))

  }
  
  def flaotToInt(number: Float)={
  var num = String.valueOf(number)
  num = num.substring(num.indexOf(".")).substring(1)
  num
  }
  
  /**
   *  Show SA screen
   */

  def doShowSAScreen(target: AjaxRequestTarget) = {
    log.debug("Storegroup from VKPMScreen")
    var submitPageParams: PageParameters = new PageParameters
    submitPageParams.set("paramPUAR", ms.selFLEnty.puar)
    submitPageParams.set("paramProName", ms.selFLEnty.assrtName)
    submitPageParams.set("pid", ms.selFLEnty.projektID)
    submitPageParams.set("paramOrderType","Price")
    submitPageParams.set("isVKFromfilter", true)
    submitPageParams.set("isFromFilter", false)
    submitPageParams.set("stgrpname", if (ms.selFLEnty.storeGroupName == null || ms.selFLEnty.storeGroupName.isEmpty()) "" else ms.selFLEnty.storeGroupName)
    submitPageParams.set("pageNo", ms.selFLEnty.pageNo)
    /* Open the SA screen */
    ms.setResponsePage(classOf[SAScreen], ms.pageParameters.mergeWith(submitPageParams))
  }
  

  
  /**
   *  Show SA screen
   */

  def doShowSTASScreen(target: AjaxRequestTarget) = {
    log.debug("Storegroup from VKPMScreen")
    var submitPageParams: PageParameters = new PageParameters
    submitPageParams.set("paramPUAR", ms.selFLEnty.puar)
    submitPageParams.set("paramProName", ms.selFLEnty.assrtName)
    submitPageParams.set("pid", ms.selFLEnty.projektID)
    submitPageParams.set("paramOrderType","Price")
    submitPageParams.set("isVKFromfilter", true)
    submitPageParams.set("isFromFilter", false)
    submitPageParams.set("stgrpname", if (ms.selFLEnty.storeGroupName == null || ms.selFLEnty.storeGroupName.isEmpty()) "" else ms.selFLEnty.storeGroupName)
     submitPageParams.set("pageNo", ms.selFLEnty.pageNo)
    /* Open the STAS screen */
    ms.setResponsePage(classOf[StockAssignmentScreen], ms.pageParameters.mergeWith(submitPageParams))
  }
  
  
  val nextDayDate = DateUtil.df format DateUtil.getNextDayDate()

  val gsonObj = new GsonBuilder().disableHtmlEscaping().create();

  val tasks = new java.util.HashMap[String, java.util.List[Task]]()

  case class Task(key: String, content: String)

 def doWebExport(storeList: ListBuffer[VKPMStoreEntity], date: String): String = {
    var xml: ListBuffer[String] = null
    val taskList = storeList.map(ele => Task(ele.avg.artNo.toString() + "-" + ele.avg.varNo.toString() + "-" + ele.avg.gebNo.toString()+ "-" +  ele.vkGebiNr.toString() + "-" + ele.hierlfd + "-" + ele.dcnr + "-" + date,  createXMLBody(ele, ele.avg.artNo.toString() + "-" + ele.avg.varNo.toString() + "-" + ele.avg.gebNo.toString()+ "-" + ele.vkGebiNr.toString() + "-" + ele.hierlfd + "-" + ele.dcnr + "-" +date).replace("\n", "")))
    tasks.put("tasks", taskList)
    val provider = new BasicCredentialsProvider()
    val credentials = new UsernamePasswordCredentials("UFM_user", "Metro-ufm-2018")
    provider.setCredentials(AuthScope.ANY, credentials);
    val client1 = HttpClientBuilder.create().setDefaultCredentialsProvider(provider).build();
    val requestURL = RootApp.PRICE_REQUEST_CLIPBOARD + "/tasks"
    val post = new HttpPut(requestURL)
    post.addHeader("content-type", "application/json")
    post.addHeader("Accept","application/json")
    val x = gsonObj.toJson(tasks)
    log.info("posted tasks:"+x)
    val entity = new ByteArrayEntity(x.getBytes("UTF-8"))
    entity.setContentType("application/json")
    entity.setContentEncoding("UTF-8")
    post.setEntity(entity);
    val response = client1.execute(post);
    val result = EntityUtils.toString(response.getEntity());
    log.debug("Web service task response code------------------"+response.getStatusLine.getStatusCode)
    log.debug("Web service task response submitted" + response)
    log.debug("Result is:" + result)
    result
    //""
  } // end of doWebExport() ${storeEntity.currNSP}
  
  
   def createXMLBody(storeEntity: VKPMStoreEntity, key: String): String = {
     
   val currNSP: Any =  flaotToInt(storeEntity.currNSP) match {
       case "0" => storeEntity.currNSP.toInt
       case _ => storeEntity.currNSP
     }
   log.debug("the converted value is: " + currNSP)
   
  val validTill=if(storeEntity.storeValidTill!=null)(DateUtil.df format storeEntity.storeValidTill) else( DateUtil.df format DateUtil.infiniteUtilDate)
   log.debug("the validTill value is: " + validTill)
   
     s"""<?xml version='1.0' encoding='UTF-8' standalone='yes'?>
    <!DOCTYPE xml>
    <IhdsTree xmlns='http://cpim.metrosystems.net/ihds-tree/1.0/' scope='odin_changeBrandInfo_MmsRequest' version='1'>
    <Transaction id='${key}' time='2016-07-05T00:00:00.000'>
    <Incident id='1'>
    <Domain>
    <correlationId>${key}</correlationId>
    <messageType>changeRequest</messageType>
    <scope_Desc>changePrice</scope_Desc>
    <requestingApplication>UFM</requestingApplication>
    <requestingUser>${ms.selFLEnty.userId}</requestingUser>
    <country>${RootApp.country.toUpperCase()}</country>
    <company>MCC</company>
    <storeNo>${storeEntity.hierlfd}</storeNo>
    <mmsArtNo>${storeEntity.avg.artNo}</mmsArtNo>
    <variant>${storeEntity.avg.varNo}</variant>
    <gebi>${storeEntity.vkGebiNr}</gebi>
    </Domain>
    <content>
    <validFrom>${nextDayDate}</validFrom>
    <validTo>${validTill}</validTo>
    <previousPrice>${currNSP}</previousPrice>
    <newPrice>${storeEntity.nsp}</newPrice>
    </content></Incident>
    </Transaction>
    </IhdsTree>"""

  } // end of createXMLBody()
}