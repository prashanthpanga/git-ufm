package net.metrosystems.ufm.common.webservice.OBU

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import java.util.Date
import scala.collection.mutable.ListBuffer
import org.apache.http.client.methods.HttpPost
import org.apache.http.impl.client.HttpClientBuilder
import net.metrosystems.base.web.RootApp
import com.google.gson.Gson
import org.apache.http.entity.StringEntity
import scala.collection.JavaConversions.asJavaList
import org.apache.http.message.BasicHeader
import org.apache.http.protocol.HTTP
import org.apache.http.util.EntityUtils
import com.google.gson.JsonParser
import scala.collection.JavaConverters._
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.stockassignment.entity.StockAssignExportGlue


@serializable
class OBUWishExport {
  var obuGlue: OBUServiceGlue = null
  def getobuServicetGlue(): OBUServiceGlue = {
    if (obuGlue == null) obuGlue = new OBUServiceGlue()
    obuGlue
  }

  /* webservice call for article wish update from scheduler and change mdls status to EXP  obu service part 1 */
  def startWishExport() {
    try {
      log.info("OBUWishExport Job triggred at " + DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)))
      val allExportProjList = getobuServicetGlue.exportProjectDetails()
      val cotReachedEntites = allExportProjList.filter(ele => isPortTimeReachedOBU(ele))
      var allArticlesForExportList = ListBuffer[OBUServiceArtEntity]()
      allArticlesForExportList = obuGlue.getAllArticlesForExp(cotReachedEntites)
      log.info("assortments reached cutoff times for OBU startWishExport" + cotReachedEntites.size + "  articles count" +allArticlesForExportList.size)      
      /* only when artlist is not empty then only we will call the service */
      if (allArticlesForExportList.size > 0 && !RootApp.obu_WS_WISH_EXP.equalsIgnoreCase("N")) {
        val reqEntity = new OBURequestEntity
        reqEntity.setArtlist(asJavaList(allArticlesForExportList.toList))
        val introEndpoint = RootApp.getOBUServiceUrl(RootApp.obu_WS_WISH_EXP, "artupdate")
        log.info("Wish update introEndpoint url --> " +introEndpoint)
      //val introEndpoint ="http://farm01-ufm-dev.was.metro.info:20100/ufm/es/mcc/v1/obc/obcservice/artupdate"
        val gson = new Gson();
        log.info("start OBUWishExport Request preparation....Call=> " + System.currentTimeMillis())
        var client = HttpClientBuilder.create().build();
        var post = new HttpPost(introEndpoint);
        val postingString = new StringEntity(gson.toJson(reqEntity)); //gson.tojson() converts your pojo to json
        post.setHeader("Accept", "application/json")
        post.setHeader("Content-type", "application/json")        
        postingString.setContentEncoding("UTF-8")        
        post.setEntity(postingString)
        val response = client.execute(post)
        if(response.getStatusLine.getStatusCode == 200){
        val result = EntityUtils.toString(response.getEntity());
        val responseEntity = gson.fromJson(result, classOf[OBUResponseEnty])
        val artList =responseEntity.getArtList.asScala.to[ListBuffer]  
        /* updating the mdls exp for SK articles */
        getobuServicetGlue.updateExpToMdls(artList)
        }
        else log.info(" OBU wishexport Response code ....Call=> " + response.getStatusLine.getStatusCode + "reason" + response.getStatusLine.getReasonPhrase)
        log.info("End OBU wishexport Request ....Call=> " + System.currentTimeMillis())
      } else {
        log.info("allArticlesForExportList size is empty and couldnt call the service")
      }

    } catch {
      case e: Exception => log.error("startWishExport was failed ", e)
    }

  }
  
  
  /* webservice call for sales info update from scheduler  obu service part 2 */
  
  def startSalesInfoUpdate() {
    try {
      log.info("OBU Sales Info update Job triggred at " + DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)))
      var allArticlesForSalesInfoUpdate = ListBuffer[OBUSalesReqArtEntity]()
      allArticlesForSalesInfoUpdate = getobuServicetGlue.getAllArtsForSalesInfoUpdate()
      /* only when artlist is not empty then only we will call the service */
     if (allArticlesForSalesInfoUpdate.size > 0 && !RootApp.obu_WS_WISH_EXP.equalsIgnoreCase("N")) {
        val reqEntity = new OBUSalesReqEntity
        reqEntity.setArtlist(asJavaList(allArticlesForSalesInfoUpdate.toList))
        val introEndpoint = RootApp.getOBUServiceUrl(RootApp.obu_WS_WISH_EXP, "salesinfoupdate")
        log.info("Sales Info update introEndpoint url --> " +introEndpoint)
        val gson = new Gson();
        log.info("start OBU Sales Info Update Request preparation....Call=> " + System.currentTimeMillis())
        var client = HttpClientBuilder.create().build();
        var post = new HttpPost(introEndpoint);
        val postingString = new StringEntity(gson.toJson(reqEntity)); //gson.tojson() converts your pojo to json
        post.setHeader("Accept", "application/json")
        post.setHeader("Content-type", "application/json")        
        postingString.setContentEncoding("UTF-8")        
        post.setEntity(postingString)
        val response = client.execute(post)
        if(response.getStatusLine.getStatusCode == 200){
       /* val result = EntityUtils.toString(response.getEntity());
        val responseEntity = gson.fromJson(result, classOf[OBUResponseEnty])
        val artList =responseEntity.getArtList.asScala.to[ListBuffer] */
        log.info(" OBU sales info  Response code ....Call=> " + response.getStatusLine.getStatusCode)
        /* updating the store exp for SK articles */
        //getobuServicetGlue.updateExpToStore(artList)
        }
        else log.info(" OBU sales info Response code ....Call=> " + response.getStatusLine.getStatusCode + "reason" + response.getStatusLine.getReasonPhrase)
        log.info("End OBU  sales info Request ....Call=> " + System.currentTimeMillis())
      } else {
        log.info("allArticlesForSalesInfoUpdate size is empty and couldnt call the sales info update service")
      }

    } catch {
      case e: Exception => log.error("startSalesInfoUpdate is failed ", e)
    }

  }
  
  /* webservice call for sales info update from screen obu service part 2 another approach useful for support */
  def runOBUSalesInfoUpdateService(storeID :String=null, projectId :String=null): OBUSalesResponseEnty ={
   var responseEnty = new OBUSalesResponseEnty() 
   try {
   log.info("runOBUSalesInfoUpdateService calling at " + DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)))
      var allArticlesForSalesInfoUpdate = ListBuffer[OBUSalesReqArtEntity]()
      allArticlesForSalesInfoUpdate = getobuServicetGlue.getAllArtsForSalesInfoUpdate(storeID,projectId)
      /* only when artlist is not empty then only we will call the service */
     if (allArticlesForSalesInfoUpdate.size > 0 && !RootApp.obu_WS_WISH_EXP.equalsIgnoreCase("N")) {
    
        val reqEntity = new OBUSalesReqEntity
        reqEntity.setArtlist(asJavaList(allArticlesForSalesInfoUpdate.toList))
        val introEndpoint = RootApp.getOBUServiceUrl(RootApp.obu_WS_WISH_EXP, "salesinfoupdate")
        val gson = new Gson();
        log.info("start OBU Sales Info Update Request preparation....Call=> " + System.currentTimeMillis())
        var client = HttpClientBuilder.create().build();
        var post = new HttpPost(introEndpoint);
        val postingString = new StringEntity(gson.toJson(reqEntity)); //gson.tojson() converts your pojo to json
        post.setHeader("Accept", "application/json")
        post.setHeader("Content-type", "application/json")        
        postingString.setContentEncoding("UTF-8")        
        post.setEntity(postingString)
        val response = client.execute(post)
        if(response.getStatusLine.getStatusCode == 200){
        val result = EntityUtils.toString(response.getEntity());
       responseEnty = gson.fromJson(result, classOf[OBUSalesResponseEnty])
        }
        else{
         responseEnty.setStatusMessage( "Error code "+response.getStatusLine.getStatusCode + "" +response.getStatusLine.getReasonPhrase )
        }
     }
   else {
        log.info("runOBUSalesInfoUpdateService size is empty and couldnt call the sales info update service")
       responseEnty.setStatusMessage(" No articles to Update Sales data ")
      }
   }
   catch {
      case e: Exception => log.error("runOBUSalesInfoUpdateService is failed ", e)
    }
   responseEnty 
  }

  /* webservice call for article wish update from scheduler and change mdls status to EXP  obu service part 3 */
  def startFinalQtyUpdated() {
        var prId:String=""
        var delDay:Date=null
    try {
      log.info("OBU FinalQtyUpdated Job triggred at " + DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)))
      val allExportProjList = getobuServicetGlue.exportProjectDetails()
      log.info("ëxported valuess"+allExportProjList.groupBy(element =>
        (element.proId, element.delDate,element.cutOff)))
      if(!RootApp.obu_WS_WISH_EXP.equalsIgnoreCase("N")){ 
        
      allExportProjList.groupBy(element =>
        (element.proId, element.delDate,element.cutOff)).foreach(ele => {
        var artFinalListForExportList = ListBuffer[OBUServiceArtEntity]()
        artFinalListForExportList = obuGlue.getAllArticlesForExp(ele._2, true)
        /* only when artlist is not empty then only we will call the service */
        var art=artFinalListForExportList.filter(ele=>{ele.getArtNumber.equals(9248)&&ele.getStoreId.equals(7004)})
        if (artFinalListForExportList.size > 0) {
          val reqEntity = new OBURequestEntity
          reqEntity.setArtlist(asJavaList(artFinalListForExportList.toList))
          val introEndpoint = RootApp.getOBUServiceUrl(RootApp.obu_WS_WISH_EXP, "finalupdate")
          val gson = new Gson();
          log.info("start startFinalQtyUpdated Request preparation....Call=> " + System.currentTimeMillis())
          var client = HttpClientBuilder.create().build();
          var post = new HttpPost(introEndpoint);
          val postingString = new StringEntity(gson.toJson(reqEntity)); //gson.tojson() converts your pojo to json
          post.setHeader("Accept", "application/json")
          post.setHeader("Content-type", "application/json")
          postingString.setContentEncoding("UTF-8")
          post.setEntity(postingString)
          val response = client.execute(post)
          if (response.getStatusLine.getStatusCode == 200) {
            log.info(" OBU startFinalQtyUpdated Request ....success " )
            val result = EntityUtils.toString(response.getEntity());
            val responseEntity = gson.fromJson(result, classOf[OBUResponseEnty])
            val artList = responseEntity.getArtList.asScala.to[ListBuffer]
            val temp=artList.filter(_.getMatch.equalsIgnoreCase("true"))
            /* updating Final allocation to the Source country for matched Articles in target */
          if((artList.filter(_.getMatch.equalsIgnoreCase("true")).size >0) && (artList.filter(!_.getOrderType.equalsIgnoreCase("PRED")).size >0))  getobuServicetGlue.insertOrUpdateFinalAllocatedQtyToArt(artList,artFinalListForExportList,ele._2.head)
          if((artList.filter(_.getMatch.equalsIgnoreCase("true")).size >0) && artList.filter(_.getOrderType.equalsIgnoreCase("PRED")).size >0 ) getobuServicetGlue.insertFinalAllocatedQtyToArt(artList,artFinalListForExportList,ele._2.head)
          /* Inserting into ZB_T_EXPORT_STEUERUNG_XD table for all  wished articles allocation is done */          
          val projReadyToExport = obuGlue.checkProjDoneForExport(ele._2.head)
          if(projReadyToExport){
           val projeExported = new StockAssignExportGlue().doExportForOBUService(ele._2.head)
           log.info(" OBU final update export ....Call=> " + response.getStatusLine.getStatusCode + "reason" + response.getStatusLine.getReasonPhrase)
          }
          
          } else log.info(" OBU startFinalQtyUpdated  Response code ....Call=> " + response.getStatusLine.getStatusCode + "reason" + response.getStatusLine.getReasonPhrase)
          log.info("End OBU startFinalQtyUpdated Request ....Call=> " + System.currentTimeMillis())
        } else {
          log.info("artFinalListForExportList size is empty and couldnt call the service")
        }
      })
      }

    } catch {
      case e: Exception => log.error("startWishExport is failed ", e)
    }
    //
  }
  

  /* convert string into int without this(: of HH:mm) */
  def StringHHmmToIntHHmm(hhmm: String): Int = {
    val time = Integer.parseInt(hhmm.replace(":", "").substring(0, 4)) // convert string into int without this(: of HH:mm) 
    time
  }

  def isPortTimeReachedOBU(ele: OBUProjEntity): Boolean = {
    var cotCheck = false
    if (!(ele.cot == null) && !ele.cot.isEmpty()) {
       cotCheck = StringHHmmToIntHHmm(DateUtil.getLocalDateTimeAutoExport(DateUtil.dateTimewithSecsFormatAutoExport.format(new Date().getTime - 0)).substring(0, 5)) >= StringHHmmToIntHHmm(ele.cot) && ele.AutoExport_flagStatus == 1
    }
    cotCheck
  }
}