package net.metrosystems.ufm.common.webservice.bbd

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


@Path("/bbddata")
class BBDService {

  val bbdOrdersGlue = new BBDOrdersGlue()

  @POST
  @Path("/load")
  @Consumes(Array(MediaType.APPLICATION_JSON))
  @Produces(Array(MediaType.APPLICATION_JSON))
  def bbdOrderInfo(order: BBDOrderRequest): Response = {
    val response = bbdOrdersGlue.getOrderInfoDetails(order.asInstanceOf[BBDOrderRequest].getItems.asScala.toList)
    Response.status(Response.Status.OK).
      entity(response).header("message", "ok").build()
  }

}