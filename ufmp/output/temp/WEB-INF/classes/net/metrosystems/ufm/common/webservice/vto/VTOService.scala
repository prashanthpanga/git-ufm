package net.metrosystems.ufm.common.webservice.vto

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
import java.net.URI
import net.metrosystems.base.web.RootAppConstants
import collection.JavaConverters._

@Path("/vtoorders")
class VTOService {

  val vtoOrdersGlue = new VTOOrdersGlue()
  val vtoOrdersSupplierExchangeGlue = new VTOOrdersSupplierExchangeGlue()
  val vtoOrdersDelDateUPDGlue = new VTOOrdersDelDateUPDGlue()
  /*
   * To get all the  orders based on supplier number.
   */
  @GET
  @Path("/{supplier}")
  @Produces(Array(MediaType.APPLICATION_JSON))
  def getOrdersJsonWithSupplier(@PathParam("supplier") supplier: Int,
                                @QueryParam("resend") resend: Boolean): VTOOrders = {
    
    vtoOrdersGlue.getOrdersForSupplier(supplier, resend)
  }

  /*
   * To get the order details based on order number.
   * ufm-590
   */
  @GET
  @Path("/")
  @Produces(Array(MediaType.APPLICATION_JSON))
  def getOrderResponse(@QueryParam("order") ord: Long): Response = {
    val vtoOrders = new VTOOrders()
    var allVTOOrders: VTOOrders = { vtoOrders.setOrders(asJavaList(List())); vtoOrders }
    val (valid, msg1, msg2) = vtoOrdersGlue.isValidOrder(ord)

    if (ord == 0) Response.status(Response.Status.BAD_REQUEST)
      .entity(allVTOOrders).header("message", RootAppConstants.WS_BAD_REQUEST).build()
    else {
      if (valid && msg1 != "")
        Response.status(Response.Status.NO_CONTENT).entity(allVTOOrders).header("message", msg1).build()
      else if (msg2 != "") Response.status(Response.Status.NO_CONTENT).entity(allVTOOrders).header("message", msg2).build()
      else {
        val vtoOrder = vtoOrdersGlue.getOrderDetails(ord)
        if (vtoOrder.getOrders.size > 0)
          Response.status(Response.Status.OK).entity(vtoOrder).header("message", "ok").build()
        else Response.status(Response.Status.NO_CONTENT).entity(vtoOrder).header("message", RootAppConstants.WS_NO_CONSUME_EXPORT).build()
      }

    }

  }
  
  @POST
  @Path("/exchange")
  @Consumes(Array(MediaType.APPLICATION_JSON))
  @Produces(Array(MediaType.APPLICATION_JSON))
  def exchangeSupplier(order:OrderRequest): Response = {
   val response = vtoOrdersSupplierExchangeGlue.getResponse4GivenSuppliers(order.asInstanceOf[OrderRequest].getOrders.asScala.toList)
    Response.status(Response.Status.OK ).
    entity(response).header("message", "ok").build()
  }

  /*
   * DelDate update for STAS, PRED, BBXD & RUSH
   *  */
  @POST
  @Path("/update")
  @Consumes(Array(MediaType.APPLICATION_JSON))
  @Produces(Array(MediaType.APPLICATION_JSON))
  def delDateUpd(delDateUpdOrderRequest: DelDateUpdOrderRequest): Response = {
    val response = vtoOrdersDelDateUPDGlue.getResponse(delDateUpdOrderRequest.asInstanceOf[DelDateUpdOrderRequest].getOrders.asScala.toList)
    Response.status(Response.Status.OK).
      entity(response).header("message", "ok").build()
  } 

}