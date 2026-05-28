package net.metrosystems.ufm.common.webservice.priceservice
import java.text.SimpleDateFormat
import scala.collection.JavaConversions.asJavaList
import javax.ws.rs.GET
import javax.ws.rs.Path
import javax.ws.rs.Produces
import javax.ws.rs.QueryParam
import javax.ws.rs.core.Response
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootAppConstants
import javax.ws.rs.core.MediaType
import javax.ws.rs.HeaderParam
import java.io.BufferedReader
import java.io.InputStreamReader
import org.apache.http.client.methods.HttpPost
import org.apache.http.impl.client.HttpClientBuilder
import net.metrosystems.base.web.RootApp
import org.json.JSONObject
import org.apache.http.client.entity.UrlEncodedFormEntity
import org.apache.http.message.BasicNameValuePair
import java.util.Date
import net.metrosystems.base.util.UFMLogger.log

@Path("/v1")
class DSDPriceService {

  val currentDate = new java.util.Date()
  val responseEnty = new DSDResponseEnty()
  val dsdOrdersPriceGlue = new DSDOrdersPriceGlue()
  val dateTimeFormat = new SimpleDateFormat("dd.MM.yyyy HH:mm:ss")
  val response = { responseEnty.setOrdersData(asJavaList(List())); responseEnty }

  /*
   * To get all the DSD orders based on date and timestamp.
   */

  @GET
  @Path("/")
  @Produces(Array(MediaType.APPLICATION_JSON))
  def getDSDOrdersResponse(@QueryParam("fromDate") fromdate: String,
                           @QueryParam("toDate") todate: String, @HeaderParam("Authorization") auth: String
                           ): Response = {
    val tokenString= if(auth!=null )auth else "NOTOKEN"
    val token = if(tokenString.length()>7)  tokenString.substring(7) else "NOTOKEN"
    if (!checkTokenValidity(token)) {
      log.error("Access to service is restricted due to invalid token received." + System.currentTimeMillis())
      responseEnty.setStatusMessage("Access to service is restricted due to invalid token received.");
      Response.status(Response.Status.UNAUTHORIZED).entity(response).build()
    } else {
      log.info("start validate inputs....Call=> " + System.currentTimeMillis())
      val fromDateRes = dsdOrdersPriceGlue.validateFromDate(fromdate)
      val toDateRes = dsdOrdersPriceGlue.validateToDate(todate)
      if (!fromDateRes._2.toString().isEmpty() || !toDateRes._2.toString().isEmpty()) {
        if (!fromDateRes._2.toString().isEmpty() && toDateRes._2.toString().isEmpty()) {
          responseEnty.setStatusMessage("Invalid from date format. Allowed formate is 'DD.MM.YYYY HH:MM:SS' ")
          Response.status(Response.Status.BAD_REQUEST).entity(response).build()
        } else if (fromDateRes._2.toString().isEmpty() && !toDateRes._2.toString().isEmpty()) {
          responseEnty.setStatusMessage("Invalid to date format. Allowed formate is 'DD.MM.YYYY HH:MM:SS' ")
          Response.status(Response.Status.BAD_REQUEST).entity(response).build()
        } else {
          responseEnty.setStatusMessage("Invalid input date format. Allowed formate is 'DD.MM.YYYY HH:MM:SS' ")
          Response.status(Response.Status.BAD_REQUEST).entity(response).build()
        }
      } else {
        log.info("end of input validation....Call=> " + System.currentTimeMillis())
        if (fromDateRes._1.isDefined) {
          if (DateUtil.isCurrDateMinus30(dateTimeFormat.parse(fromDateRes._1.get))) {
            responseEnty.setStatusMessage(RootAppConstants.WS_GIVEN_DATES_LIMIT_EXCEED)
            Response.status(204).entity(response).build()
          } else {
            if (fromDateRes._1.isDefined && toDateRes._1.isDefined) {
              val fromDate = dateTimeFormat.parse(fromDateRes._1.get)
              val toDate = dateTimeFormat.parse(toDateRes._1.get)
              if (fromDate.before(toDate)) {
                val isSameDay = DateUtil.isSameDay(fromDate, toDate)
                if (isSameDay) {
                  log.info("start fetching DSD data for input req....Call=> " + System.currentTimeMillis())
                  val resultOrders = dsdOrdersPriceGlue.getDSDOrders(fromDateRes._1.get, toDateRes._1.get)
                  Response.status(Response.Status.OK).entity(resultOrders).build()
                } else {
                  responseEnty.setStatusMessage(RootAppConstants.WS_GIVEN_FROM_TO_DATES)
                  Response.status(Response.Status.BAD_REQUEST).entity(response).build()
                }
              } else {
                response.setStatusMessage("Given todate should be after fromDate")
                Response.status(Response.Status.BAD_REQUEST)
                  .entity(response).build()
              }
            } else if (fromDateRes._1.isDefined && !toDateRes._1.isDefined) {
              if (DateUtil.isCurrentDate(DateUtil.df.parse(fromDateRes._1.get))) {
                log.info("start fetching DSD data for input req....Call=> " + System.currentTimeMillis())
                val resultOrders = dsdOrdersPriceGlue.getDSDOrders(fromDateRes._1.get, dateTimeFormat.format(new Date()))
                Response.status(Response.Status.OK).entity(resultOrders).build()
              } else {
                log.info("start fetching DSD data for input req....Call=> " + System.currentTimeMillis())
                val resultOrders = dsdOrdersPriceGlue.getDSDOrders(fromDateRes._1.get, dateTimeFormat.format(DateUtil.atEndOfDay(dateTimeFormat.parse(fromDateRes._1.get))).toString)
                Response.status(Response.Status.OK).entity(resultOrders).build()
              }
            } else Response.status(Response.Status.BAD_REQUEST)
              .entity(response).build()
          }
        } else {
          log.info("Missing input parameters from/to dates....=> " + System.currentTimeMillis())
          response.setStatusMessage(RootAppConstants.INVALID_REQUEST)
          Response.status(Response.Status.BAD_REQUEST)
            .entity(response).build()
        }
      }
    }
  }

  private def checkTokenValidity(token: String): Boolean = {
    val introEndpoint = RootApp.getIdamUrl._1
    
    log.info("start token introspection....Call=> " + System.currentTimeMillis())
    val authorization = RootApp.getIdamUrl._2
    var client = HttpClientBuilder.create().build();
    var post = new HttpPost(introEndpoint);
    post.setHeader("Authorization", authorization);
    //var urlParameters = new ArrayList[NameValuePair]();
    //urlParameters.add(new BasicNameValuePair("token", token));
    post.setEntity(new UrlEncodedFormEntity(asJavaList(List(new BasicNameValuePair("token", token))), "UTF-8"));
    var response = client.execute(post);
    var rd = new BufferedReader(new InputStreamReader(response.getEntity().getContent()));
    val line = rd.readLine()
    var json = new JSONObject(line)
    var isActive = json.getBoolean("active")
    log.info("end token introspection....Call=> " + System.currentTimeMillis())
    isActive
  }
}

