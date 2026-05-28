package net.metrosystems.ufm.common.webservice.OBU

import scala.collection.JavaConversions.asJavaList
import javax.ws.rs.Path
import javax.ws.rs.Produces
import javax.ws.rs.core.Response
import javax.ws.rs.core.MediaType
import net.metrosystems.base.util.UFMLogger.log
import javax.ws.rs.POST
import javax.ws.rs.Consumes
import collection.JavaConverters._
import scala.collection.mutable.ListBuffer
import javax.ws.rs.QueryParam
import net.metrosystems.base.web.RootAppConstants
import org.apache.http.util.EntityUtils
import com.google.gson.Gson
import javax.ws.rs.GET


@Path("/obuservice")
class OBUService {
  val responseEnty = new OBUResponseEnty()
  val dsdOrdersPriceGlue = new OBUServiceGlue()
  val response = { responseEnty.setArtList(asJavaList(List())); responseEnty }
  val obcGlue = new OBUServiceGlue()
  val obuWishExport = new OBUWishExport

  @POST
  @Path("/artupdate")
  @Consumes(Array(MediaType.APPLICATION_JSON))
  @Produces(Array(MediaType.APPLICATION_JSON))
  def getObcUpdateResponse(oburequestentity: OBURequestEntity): Response = {
    log.info("start validate inputs....Call=> " + System.currentTimeMillis())

    val response = obcGlue.getResponse4ArtUpdate(oburequestentity.asInstanceOf[OBURequestEntity].getArtlist.asScala.toList)
    Response.status(Response.Status.OK).
      entity(response).header("message", "ok").build()

  }

  @POST
  @Path("/salesinfoupdate")
  @Consumes(Array(MediaType.APPLICATION_JSON))
  @Produces(Array(MediaType.APPLICATION_JSON))
  def getObuSalesInfoUpdateResponse(obusalesrequestentity: OBUSalesReqEntity): Response = {
    log.info("start getObuSalesInfoUpdateResponse ...Call=> " + System.currentTimeMillis())
    val response = obcGlue.getResponse4SalesUpdate(obusalesrequestentity.asInstanceOf[OBUSalesReqEntity].getArtlist.asScala.toList)
	
    Response.status(Response.Status.OK).
      entity(response).header("message", "ok").build()

  }
  
  @POST
  @Path("/callingobusalesinfoupdate")
  @Consumes(Array(MediaType.APPLICATION_JSON))
  @Produces(Array(MediaType.APPLICATION_JSON))
  def getObuSalesInfoUpdateResponse: Response = {
    log.info("start getObuSalesInfoUpdateResponse....Call=> " + System.currentTimeMillis())

    val response = obuWishExport.runOBUSalesInfoUpdateService()
    Response.status(Response.Status.OK).
      entity(response).header("message", "ok").build()

  }
  
  @GET
  @Path("/obusalesinfoupdateforstore")
  @Consumes(Array(MediaType.APPLICATION_JSON))
  @Produces(Array(MediaType.APPLICATION_JSON))
  def getObuSalesInfoUpdateResponse(@QueryParam("store") storeID: Int): Response = {
    log.info("start getObuSalesInfoUpdateResponse....Call=> " + System.currentTimeMillis())
    if (storeID == 0) Response.status(Response.Status.BAD_REQUEST)
      .entity(responseEnty).header("message", RootAppConstants.WS_BAD_REQUEST).build()
    else {
    val response = obuWishExport.runOBUSalesInfoUpdateService(storeID.toString())
      Response.status(Response.Status.OK).
      entity(response).header("message", "ok").build()
      
    }
  }
  
  @GET
  @Path("/obusalesinfoupdateforproj")
  @Consumes(Array(MediaType.APPLICATION_JSON))
  @Produces(Array(MediaType.APPLICATION_JSON))
  def getObuSalesInfoUpdateResponse(@QueryParam("project") projectID: Long): Response = {
    log.info("start getObuSalesInfoUpdateResponse....Call=> " + System.currentTimeMillis())
    var responseEnty = new OBUSalesResponseEnty() 
    if (projectID == 0) Response.status(Response.Status.BAD_REQUEST)
      .entity(responseEnty).header("message", RootAppConstants.WS_BAD_REQUEST).build()
    else {
    val response = obuWishExport.runOBUSalesInfoUpdateService(projectId=projectID.toString())
    Response.status(Response.Status.OK).
      entity(response).header("message", "ok").build()
    }
  }
  
  
  
  @POST
  @Path("/finalupdate")
  @Consumes(Array(MediaType.APPLICATION_JSON))
  @Produces(Array(MediaType.APPLICATION_JSON))
  def getObcFinalUpdateResponse(oburequestentity: OBURequestEntity): Response = {
    log.info("start getObcFinalUpdateResponse ..Call=> " + System.currentTimeMillis())

    val response = obcGlue.getResponse4ArtFinalUpdate(oburequestentity.asInstanceOf[OBURequestEntity].getArtlist.asScala.toList)
    Response.status(Response.Status.OK).
      entity(response).header("message", "ok").build()

  }
  
}

