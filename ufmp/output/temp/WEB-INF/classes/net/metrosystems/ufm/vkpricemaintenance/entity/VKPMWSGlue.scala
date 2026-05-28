package net.metrosystems.ufm.vkpricemaintenance.entity

import java.sql.ResultSet
import net.metrosystems.base.persistence.DBGlue
import scala.collection.mutable.ListBuffer
import java.sql.PreparedStatement
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.UFMLogger.log
import java.sql.SQLException
import org.apache.http.impl.client.BasicResponseHandler
import org.apache.http.auth.UsernamePasswordCredentials
import org.apache.http.impl.client.HttpClientBuilder
import org.apache.http.client.methods.HttpGet
import org.apache.http.impl.client.BasicCredentialsProvider
import org.apache.http.auth.AuthScope
import org.apache.http.client.methods.HttpDelete
import org.apache.http.entity.ByteArrayEntity
import java.net.HttpURLConnection
import java.net.URL
import org.apache.http.client.methods.HttpEntityEnclosingRequestBase
import com.google.gson.GsonBuilder
import org.apache.http.client.utils.URIBuilder
import java.net.URI
import org.apache.http.entity.StringEntity
import org.apache.http.entity.ContentType
import scala.util.Try

class VKPMWSGlue extends DBGlue[VKPMFlatEntity] {

  def defaultMapping = (rs: ResultSet) => {
    VKPMFlatEntity(rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr"), rs.getInt("lager_lief_nr"), rs.getFloat("avbp"), rs.getFloat("weightratio"), rs.getFloat("av_nnek"), rs.getInt("vk_gebi_nr"))

  } // end of  defaultMapping() 
  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

  def save() = {}
  def save(entitiy: VKPMFlatEntity) = {}
  def update(entity: VKPMFlatEntity) = {}

  /* Authentication of service-phalanx */
  val provider = new BasicCredentialsProvider()
  val credentials = new UsernamePasswordCredentials("UFM_user", "Metro-ufm-2018")
  provider.setCredentials(AuthScope.ANY, credentials);
 // val client1 = HttpClientBuilder.create().setDefaultCredentialsProvider(provider).build();
  val gsonObj = new GsonBuilder().disableHtmlEscaping().create()

  /*To check response Clipboard isEmpty or Not*/
  def isEmptyClipboard() {
    val httpClient  = HttpClientBuilder.create().setDefaultCredentialsProvider(provider).build();
    val responseURL = RootApp.getResponseURL + "/is-empty"
    val getResponce = new HttpGet(responseURL)
    getResponce.addHeader("content-type", "application/xml")
    getResponce.addHeader("Accept", "application/xml")
    val response = httpClient.execute(getResponce)
    val handler = new BasicResponseHandler()
    val body = handler.handleResponse(response)
    var xmlContent = body.replace("""<?xml version="1.0" encoding="UTF-8"?>""", "").replace("""<?xml version="1.0" encoding="UTF-8" standalone="yes"?>""", "")
    val status = scala.xml.XML.loadString(xmlContent).text
    log.debug("is a Empty Clipboard: " + status)
    val code = response.getStatusLine().getStatusCode()
    log.debug("Result is: " + code)
    Try(status.toBoolean).getOrElse(false) match {
      case false =>  doGetExportesponce
      case true => // Nothing
    }
    
  } // end of isEmptyClipboard

  /*If the Clipboard is not Empty
   * To get the response from response Clipboard*/
  def doGetExportesponce(): String = {
    val httpClient  = HttpClientBuilder.create().setDefaultCredentialsProvider(provider).build();
    val responseURL = RootApp.getResponseURL + "/tasks?amount=200"
    val getResponce = new HttpGet(responseURL)
    getResponce.addHeader("content-type", "application/xml")
    getResponce.addHeader("Accept", "application/xml")
    val response = httpClient.execute(getResponce)
    val handler = new BasicResponseHandler()
    val body = handler.handleResponse(response)
    val code = response.getStatusLine().getStatusCode()
    log.debug("Web service task response submitted: " + body)
    log.debug("Result is:" + code)
    if (code == 200 && body.size > 0) {
      val responceEntites = getResponceEntites(body)
      responceEntites.map(ele=>log.info("response from SP WS" + ele))
      updateStatus4Responce(responceEntites)
      doDeleteExportEntites(responceEntites)
    }
    "0"
    //""
  } // end of doGetExportesponce()

  def getResponceEntites(responceString: String) = {
    val responceEntites = ListBuffer[VKPMWSResponceEntity]()
    try {
      var x = responceString.replace("""<?xml version="1.0" encoding="UTF-8"?>""", "").replace("""<?xml version="1.0" encoding="UTF-8" standalone="yes"?>""", "").replace("""<?xml version="1.0" encoding="UTF-8" standalone="no"?>""", "")
      val taskArray = (scala.xml.XML.loadString(x) \ "task").toArray
      taskArray.foreach(task => {
        val country = (task \\ "country").headOption match { case Some(x) => x.text; case None => "" }
        val salesline = (task \\ "company").headOption match { case Some(x) => x.text; case None => "" }
        val correlationId = ((task \\ "correlationId").headOption match { case Some(x) => x.text; case None => "" })
        val splittedCorrelationId = correlationId.split("-")
        if (country.toUpperCase() == RootApp.country.toUpperCase() && salesline.equalsIgnoreCase("MCC") && correlationId.size > 3) {
          val messageValue = ListBuffer[String]()
          val statuscode = (task \\ "statuscode").headOption match { case Some(x) => x.text; case None => "" }
          (task \\ "messageText").toArray.foreach(ele => messageValue.+=(ele.text))
          responceEntites.+=(VKPMWSResponceEntity(correlationId, splittedCorrelationId(0).toInt, splittedCorrelationId(1).toInt, splittedCorrelationId(2).toInt, splittedCorrelationId(3).toInt, splittedCorrelationId(4).toInt, splittedCorrelationId(5).toInt, statuscode, messageValue))
        }

      })
    } catch {
      case ex: Exception => log.error("getResponceEntites failed", ex)
    }

    responceEntites

  }

  /**
   * Update the store price status based on the WS response received from response clip board
   *  Status code = 0  -> SUCCESS [EXP]
   *  Status code = -1  -> ERROR or WARNING [ERR]
   */
  def updateStatus4Responce(entites: ListBuffer[VKPMWSResponceEntity]) = {
    val con = RootApp.datasource.getConnection
    var prst: PreparedStatement = null
    val successEntityList = entites.filter(ele => (ele.statuscode=="0") || (ele.statuscode == "1"))//_.statuscode == "0"
    val errorEntityList = entites.filter(_.statuscode == "-1")
    try {
      prst = con.prepareStatement(updateSuccessStatus)
      successEntityList.foreach(ele => {
        prst.setString(1, RootAppConstants.STATUS_EXP)
        prst.setInt(2, ele.artNr)
        prst.setInt(3, ele.varNr)
        prst.setInt(4, ele.gebiNr)
        prst.setInt(5, ele.vkGebiNr)
        prst.setInt(6, ele.dcNr)
        prst.setInt(7, ele.hierLfd)
        prst.addBatch()

      })
      if (successEntityList.size > 0) prst.executeBatch()
      prst = con.prepareStatement(updateErrorStatus)
      errorEntityList.foreach(ele => {
        prst.setString(1, RootAppConstants.STATUS_ERR)
        prst.setInt(2, ele.artNr)
        prst.setInt(3, ele.varNr)
        prst.setInt(4, ele.gebiNr)
        prst.setInt(5, ele.vkGebiNr)
        prst.setInt(6, ele.dcNr)
        prst.setInt(7, ele.hierLfd)
        prst.addBatch()
      })
      if (errorEntityList.size > 0) prst.executeBatch()

    } catch {
      case sqlEx: SQLException => log.error("updateStatus4Responce failed", sqlEx)
      case ex: Exception       => log.error("updateStatus4Responce failed", ex)
    } finally {
      if (prst != null) prst.close
      if (con != null) con.close
    }

  } // end of updateStatus4Responce

  /*To delete the processed tasks on response Clipboard*/
  def doDeleteExportEntites(responseEntites: ListBuffer[VKPMWSResponceEntity]) = {
    responseEntites.foreach(ele => {
      try{
      val httpClient = HttpClientBuilder.create().setDefaultCredentialsProvider(provider).build();
      val taskKey = createJsonBody(ele.correlationId)
      log.debug("Delete task key is:" + taskKey)
      val deleteURL = RootApp.getResponseURL + "/tasks"
      val httpDelete = new HttpDeleteWithBody(deleteURL)
      httpDelete.addHeader("content-type", "application/json")
      httpDelete.addHeader("Accept","application/json")
      httpDelete.setHttpDeleteWithBody()
      val entity = new StringEntity(taskKey, ContentType.APPLICATION_JSON);
      entity.setContentType("application/json")
      entity.setContentEncoding("UTF-8")
      httpDelete.setEntity(entity)
      val response = httpClient.execute(httpDelete)
      val code = response.getStatusLine().getStatusCode()
      log.debug("DeleteResponse Status :" + response.getStatusLine())
      log.debug("DeleteResult is:" + code)
      log.debug("Web service task delete response submitted" + response)
      }catch{
        case ex: Exception => log.error("doDeleteExportEntites failed", ex)
      }
      
    })
  } // end of doDeleteExportEntites

  //preparing a key to delete a task
  def createJsonBody(key: String): String = {

    s"""{  "tasks": [{ "key": "${key}"} ]}"""
  } // end of createJsonBody

  val updateSuccessStatus = """
    update zb_price_details set status=?, aend_pers_nr='WS_UPDATE', letz_aend_dat = sysdate
    where 1=1 
    and  price_id in ( select id from  zb_price where art_nr=? and var=? and ek_gebi_nr=? and vk_gebi_nr=? and lager_lief_nr=?)
    and hier_lfd = ?
    """

  val updateErrorStatus = """
    update zb_price_details set status=?, aend_pers_nr='WS_UPDATE', letz_aend_dat = sysdate
    where 1=1 
    and  price_id in ( select id from  zb_price where art_nr=? and var=? and gebi_nr=? and vk_gebi_nr=? and lager_lief_nr=?)
    and hier_lfd = ?
    """

}

case class VKPMWSResponceEntity(correlationId: String, artNr: Int, varNr: Int, gebiNr: Int, vkGebiNr: Int, hierLfd: Int, dcNr: Int, statuscode: String, messages: ListBuffer[String])

/*object HttpDeleteWithBody {

  val METHOD_NAME: String = "DELETE"

}
*/
class HttpDeleteWithBody(uri: String) extends  HttpEntityEnclosingRequestBase() {
  val METHOD_NAME = "DELETE"
  
   def getMethod(): String = METHOD_NAME
   
   def setHttpDeleteWithBody() = {
    setURI(URI.create(uri))
  }


}