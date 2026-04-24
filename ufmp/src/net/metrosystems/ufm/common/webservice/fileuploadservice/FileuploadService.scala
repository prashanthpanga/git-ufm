package net.metrosystems.ufm.common.webservice.fileuploadservice

import javax.ws.rs.Path
import javax.ws.rs.{GET, Path}
import java.text.SimpleDateFormat
import javax.ws.rs.core.Response.Status
import javax.ws.rs.core.{MediaType, Response}
import javax.ws.rs.{Produces, PathParam, QueryParam}
import javax.ws.rs.core.Context
import javax.ws.rs.core.HttpHeaders
import scala.collection.JavaConversions.asJavaList
import javax.ws.rs.POST
import javax.ws.rs.Consumes
import net.metrosystems.base.web.RootAppConstants
import collection.JavaConverters._

@Path("/data")
class FileuploadService {

  val FileuploadServiceGlue = new FileuploadServiceGlue()

  @POST
  @Path("/load")
  @Consumes(Array(MediaType.APPLICATION_JSON))
  @Produces(Array(MediaType.APPLICATION_JSON))
  def bbdOrderInfo(order: FileuploadServiceRequest): Response = {
    val response = FileuploadServiceGlue.getOrderInfoDetails(order.asInstanceOf[FileuploadServiceRequest].getItems.asScala.toList)
    Response.status(Response.Status.OK).
      entity(response).header("message", "ok").build()
  }
  
   
  @POST
  @Path("/omstockdistributioncurrent")
  @Consumes(Array(MediaType.APPLICATION_JSON))
  @Produces(Array(MediaType.APPLICATION_JSON))
  def OMStockDistributionCurrentInfo(order: FileuploadServiceRequest): Response = {
    val response = FileuploadServiceGlue.getOrderInfoDetailsForomStockQtyDistCurrent(order.asInstanceOf[FileuploadServiceRequest].getItems.asScala.toList)
    Response.status(Response.Status.OK).
      entity(response).header("message", "ok").build()
  }
}