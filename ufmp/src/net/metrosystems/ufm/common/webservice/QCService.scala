package net.metrosystems.ufm.common.webservice

import javax.ws.rs.GET
import javax.ws.rs.Path
import javax.ws.rs.PathParam
import javax.ws.rs.Produces
import javax.ws.rs.core.MediaType
import javax.ws.rs.core.Response

 /**
   * paths localhost:8081/ufmp/qc/orders/85590
   * 
   */

@Path("/orders")
class QCService {
  val ordglue: WHOrdersGlue = new WHOrdersGlue()

  /**
   * Produces Json formated output
   *
   * @param dc
   *            : Input parameter (ex: 85590, 85591 etc)
   * @return Purchase orders list which will be delivered to @dc (default is +3
   *         days future orders)
   */
  @GET
  @Path("/{dc}")
  @Produces(Array(MediaType.APPLICATION_JSON))
  def getOrdersJson(@PathParam("dc") dc: Int): Response = {
    Response.status(Response.Status.OK)
      .entity(ordglue.getOrdersForDC(dc)).build()
  }

  /**
   * Produces Json formated output
   *
   * @param dc
   *            : Input parameter (ex: 85590, 85591 etc)
   * @param days
   *            : Input parameter to consider the orders in current days list which will be delivered
   *            to @dc in future (sysdate+ @days).
   * @return Purchase orders list
   */
  @GET
  @Path("/{dc}/{days}")
  @Produces(Array(MediaType.APPLICATION_JSON))
  def getOrdersJsonWithDays(@PathParam("dc") dc: Int,
                            @PathParam("days") days: Int): WHOrders = {
    ordglue.getOrdersForDC(dc, days)
  }

  /*
   * To handle invalid request
   */
  @GET
  @Path("/xml")
  @Produces(Array(MediaType.TEXT_PLAIN))
  def getOrdersxmlResponse(): Response = {
    Response.status(Response.Status.BAD_REQUEST)
      .entity("Not a valid input request").build()
  }

  /**
   * Produces xml formated output
   *
   * @param dc
   * : Input parameter (ex: 85590, 85591 etc)
   * @return Purchase orders list which will be delivered to dc (default is +3
   *         days future orders)
   */
  @GET
  @Path("/xml/{dc}")
  @Produces(Array(MediaType.APPLICATION_XML))
  def getOrdersasXML(@PathParam("dc") dc: Int): WHOrders = {
    ordglue.getOrdersForDC(dc)
  }

  /**
   * Produces xml formated output
   *
   * @param dc
   *            : Input parameter (ex: 85590, 85591 etc)
   * @param days
   *            : Input parameter to consider the orders in current days list which will be delivered
   *            to @dc in future (sysdate+ @days).
   * @return Purchase orders list
   */
  @GET
  @Path("/xml/{dc}/{days}")
  @Produces(Array(MediaType.APPLICATION_XML))
  def getOrdersasXMLwithDays(@PathParam("dc") dc: Int,
                             @PathParam("days") days: Int): WHOrders = {
    ordglue.getOrdersForDC(dc, days)
  }

  /*
	 * To handle invalid request
	 */
  @GET
  @Path("/")
  @Produces(Array(MediaType.TEXT_PLAIN))
  def getOrderstextResponse(): Response = {
    Response.status(Response.Status.BAD_REQUEST)
      .entity("Not a valid input request").build()
  }
}