package net.metrosystems.ufm.storequantities

import net.metrosystems.ufm.storequantities.entity.StoreQtyArticleEntity
import javax.net.ssl._
import net.liftweb.json._
import java.security.cert.X509Certificate
import scala.io.Source
import scala.collection.mutable.ListBuffer
import org.json.JSONObject
import scala.collection.JavaConverters._
import net.metrosystems.ufm.storequantities.entity.StoreQtySelectedFilterEntity
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.storequantities.entity.SQOpenOrdersEntity
import net.metrosystems.ufm.storequantities.entity.SQStockSummaryEntity
import net.metrosystems.ufm.storequantities.entity.SQMoveHistoryEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
import akka.actor.Actor
import net.metrosystems.ufm.storequantities.entity.SQOpenOrderArticleEntity
import org.apache.http.impl.client.DefaultHttpClient
import org.apache.http.client.methods.HttpPost
import org.apache.http.entity.ByteArrayEntity
import org.apache.http.util.EntityUtils
import java.text.SimpleDateFormat
import java.util.{Date, TimeZone,Calendar}
import net.metrosystems.ufm.storequantities.entity.SelloutDetailsEntity
import net.metrosystems.ufm.storequantities.entity.StoreQtyGlue
import java.util.Base64
import org.apache.http.impl.client.HttpClients
import org.apache.http.message.BasicHeader
import org.apache.http.entity.StringEntity
import org.apache.http.client.entity.UrlEncodedFormEntity
import org.apache.http.message.BasicNameValuePair
import org.apache.http.NameValuePair
import scala.util.{Failure, Success, Try}
import scala.collection.JavaConverters._
import net.metrosystems.base.web.RootAppConstants
import java.io.BufferedReader
import java.io.InputStreamReader
import org.apache.http.impl.client.HttpClientBuilder
import scala.collection.JavaConversions.asJavaList
import scala.collection.mutable.ListBuffer


case class MovementDetails(val systemStock: SStock, val markDownStock: MDStock)

case class StockRelatedData(dailyMeanSales: Option[String], stockCoverage: Option[String], systemStock: Option[String])

case class SStock(val GR: Option[Float], val SALES: Option[Float], val SC: Option[Float])

case class MDStock(val LABEL: Option[Float], val SALES: Option[Float])

case class OpenOrders(supplierNumber: Option[Int], quantity: Option[Float], orderNumber: Option[String], orderDate: Option[String], deliveryDate: Option[String])

case class SystemStock(lotNo: Option[String], quantity: Option[Float], lastGRDate: Option[String], lastSalesDate: Option[String], lastSCDate: Option[String])

case class StockSummaryDetails(availableStock: Option[Float],
                               blockedStock: Option[Float],
                               consignmentStock: Option[Float],
                               markDownStock: Option[Float],
                               normalStock: Option[Float],
                               openMovement: Option[Float],
                               reservation: Option[Float],
                               systemStock: Option[Float])

case class Country(country: Option[String],
                   salesLine: Option[String],
                   locationId: Option[Int],
                   articleNo: Option[Int],
                   variant: Option[Int],
                   bundleNo: Option[Int],
                   bundleContent: Option[String],
				   stockRelatedData: StockRelatedData,
                   movementDetails: MovementDetails,
                   openOrders: Array[OpenOrders],
                   systemStock: Array[SystemStock],
                   stockSummary: StockSummaryDetails,
                   message: Option[String],
                   returnCode: Option[Int])


// Bypasses both client and server validation.
object MovieCertificate extends X509TrustManager {
  val getAcceptedIssuers = null
  def checkClientTrusted(x509Certificates: Array[X509Certificate], s: String) = {}
  def checkServerTrusted(x509Certificates: Array[X509Certificate], s: String) = {}
}

// Verifies all host names by simply returning true.
object VerifiesAllHostNames extends HostnameVerifier {
  def verify(s: String, sslSession: SSLSession) = true
}

object StoreQtyWebservice {
  implicit val formats = DefaultFormats

  // SSL Context initialization and configuration
  val sslContext = SSLContext.getInstance("SSL")
  sslContext.init(null, Array(MovieCertificate), new java.security.SecureRandom())
  HttpsURLConnection.setDefaultSSLSocketFactory(sslContext.getSocketFactory)
  HttpsURLConnection.setDefaultHostnameVerifier(VerifiesAllHostNames)
}

/*
 * To get openOrders details, movement details and stockSummary details
 * from MOVIE Application through HttpPost call by using body 
 * give inputs country, salesLine, LocationId(sid), artNr, var, bundleNo
 * other one is dataGroups
 * "OPOR" means openOrders
 * "MODE" means movement details
 * "SYST" means systemstock
 */
class StockDetails extends Actor {
  implicit val formats = DefaultFormats
  val dfMovie = new SimpleDateFormat("yyyy-MM-dd")
  var storeQtyGlue = new StoreQtyGlue()
 
   
  //ufm-573 sku demand 
  override def receive: Receive = {
    case (artEntityList: HashMap[ArtVarGeb, StoreQtyArticleEntity], sid: String, startDate: String, endDate: String, currentDate: String , token:String) => {

      def getAvgJson = {
        artEntityList.map(ele => {
          s"""{
      "articleNo": ${ele._2.artNr},
      "variant": ${ele._2.varNr},
      "bundles": [
        {
           "bundleNo": ${ele._2.skuBdl}
        }
      ]
    }"""
        }).mkString(",")
      }

      val bodyObj = s"""
       {
  "consumer": "UFM",
  "country": "${RootApp.country.toUpperCase()}",
  "salesLine": "MCC",
  "locationId": [${sid}],
  "articles": [
    """ + getAvgJson + s"""
  ],
  "dataGroups": [
   {
      "dataGroup": "SYST"
    },
   {
      "dataGroup": "OPOR",
      "deliveryDateRange": {
        "startDate": "${startDate}",
        "endDate": "${endDate}"
      }
    },
    {
      "dataGroup": "MODE",
      "bookingDate": "${currentDate}"
    },
    {
     "dataGroup": "STRD"
    }
  ]
}
       """
      try{
      if(RootApp.considerMovieIdam.equalsIgnoreCase("J")){
      val post = new HttpPost(RootApp.movieNewURL)
      val client = new DefaultHttpClient
      val entity = new ByteArrayEntity(bodyObj.getBytes("UTF-8"))
      post.setHeader(new BasicHeader("Authorization", s"Bearer $token"))
      entity.setContentType("application/json")
      entity.setContentEncoding("UTF-8")
      post.setEntity(entity);
      val res = client.execute(post)
      val result = EntityUtils.toString(res.getEntity());
      val jsonObj = parse(result.mkString)
      val country = (jsonObj \\ "stockDetails")
      if (!country.children.isEmpty) {
        implicit val orderInfo = country.extract[Array[Country]]
        orderInfo.foreach { c =>
          {
            try {
              val artEntity = artEntityList.map(_._2).filter(ele => Option(ele.artNr) == c.articleNo && Option(ele.varNr) == c.variant && Option(ele.skuBdl) == c.bundleNo)
                if (artEntity != null) {
                  artEntity.foreach { artEntity =>
                    {
                  for (openOrders <- c.openOrders) {
                    
                    val openOrder= SQOpenOrderArticleEntity(artEntity.sortGrpNr,
                      artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      "",
                      0,
                      convertDate(openOrders.orderDate.getOrElse("")),
                      convertDate(openOrders.deliveryDate.getOrElse("")),
                      0f,
                      openOrders.quantity.getOrElse(0f),
                      0,
                      openOrders.orderNumber.getOrElse("0").toLong,
                      "",
                      "",
                      0)
                      openOrder.skuBdl=artEntity.skuBdl.toString
                      artEntity.openOrdersList +=openOrder
                  }
                  for (systemStock <- c.systemStock) {
                    artEntity.moveWSHistoryEntity += SQMoveHistoryEntity(artEntity.sortGrpNr,
                      artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      0f,
                      lastRecipe = (convertDate(systemStock.lastGRDate.getOrElse(null)),
                        c.movementDetails.systemStock.GR.getOrElse(0f).toFloat),
                      lastStockCorr = (convertDate(systemStock.lastSCDate.getOrElse(null)),
                        c.movementDetails.systemStock.SC.getOrElse(0f).toFloat),
                      lastSales = (convertDate(systemStock.lastSalesDate.getOrElse(null)),
                        c.movementDetails.systemStock.SALES.getOrElse(0f).toFloat))
                  }

                  artEntity.stockSummaryEntity = SQStockSummaryEntity(c.stockSummary.availableStock.getOrElse(0f),
                    c.stockSummary.blockedStock.getOrElse(0f),
                    c.stockSummary.normalStock.getOrElse(0f),
                    c.stockSummary.markDownStock.getOrElse(0f),
                    c.stockSummary.reservation.getOrElse(0f),
                    c.stockSummary.systemStock.getOrElse(0f))
                  //_storeSales
                  artEntity.storeStock_=(c.stockSummary.availableStock.getOrElse(0f))
                  artEntity.storeSales_=(c.movementDetails.systemStock.SALES.getOrElse(0f).toFloat)
				  artEntity.dms_=(toFloat(c.stockRelatedData.dailyMeanSales.getOrElse("").toString).getOrElse(0f))
                }
              }
                 } else { log.error("Movie response not matched to the given article" + c) } 
            } catch {
              case ex: Exception => log.error("WS call setting failed: " + ex.getMessage)
            }
          }
        }
      }
      }
      else{  
      val post = new HttpPost(RootApp.movieURL)
      val client = new DefaultHttpClient
      val entity = new ByteArrayEntity(bodyObj.getBytes("UTF-8"))
      entity.setContentType("application/json")
      entity.setContentEncoding("UTF-8")
      post.setEntity(entity);
      val res = client.execute(post)
      val result = EntityUtils.toString(res.getEntity());
      val jsonObj = parse(result.mkString)
      val country = (jsonObj \\ "stockDetails")
      if (!country.children.isEmpty) {
        implicit val orderInfo = country.extract[Array[Country]]
        orderInfo.foreach { c =>
          {
            try {
              val artEntity = artEntityList.map(_._2).filter(ele => Option(ele.artNr) == c.articleNo && Option(ele.varNr) == c.variant && Option(ele.skuBdl) == c.bundleNo)
                if (artEntity != null) {
                  artEntity.foreach { artEntity =>
                    {
                  for (openOrders <- c.openOrders) {
                    
                    val openOrder= SQOpenOrderArticleEntity(artEntity.sortGrpNr,
                      artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      "",
                      0,
                      convertDate(openOrders.orderDate.getOrElse("")),
                      convertDate(openOrders.deliveryDate.getOrElse("")),
                      0f,
                      openOrders.quantity.getOrElse(0f),
                      0,
                      openOrders.orderNumber.getOrElse("0").toLong,
                      "",
                      "",
                      0)
                      openOrder.skuBdl=artEntity.skuBdl.toString
                      artEntity.openOrdersList +=openOrder
                  }
                  for (systemStock <- c.systemStock) {
                    artEntity.moveWSHistoryEntity += SQMoveHistoryEntity(artEntity.sortGrpNr,
                      artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      0f,
                      lastRecipe = (convertDate(systemStock.lastGRDate.getOrElse(null)),
                        c.movementDetails.systemStock.GR.getOrElse(0f).toFloat),
                      lastStockCorr = (convertDate(systemStock.lastSCDate.getOrElse(null)),
                        c.movementDetails.systemStock.SC.getOrElse(0f).toFloat),
                      lastSales = (convertDate(systemStock.lastSalesDate.getOrElse(null)),
                        c.movementDetails.systemStock.SALES.getOrElse(0f).toFloat))
                  }

                  artEntity.stockSummaryEntity = SQStockSummaryEntity(c.stockSummary.availableStock.getOrElse(0f),
                    c.stockSummary.blockedStock.getOrElse(0f),
                    c.stockSummary.normalStock.getOrElse(0f),
                    c.stockSummary.markDownStock.getOrElse(0f),
                    c.stockSummary.reservation.getOrElse(0f),
                    c.stockSummary.systemStock.getOrElse(0f))
                  //_storeSales
                  artEntity.storeStock_=(c.stockSummary.availableStock.getOrElse(0f))
                  artEntity.storeSales_=(c.movementDetails.systemStock.SALES.getOrElse(0f).toFloat)
          artEntity.dms_=(toFloat(c.stockRelatedData.dailyMeanSales.getOrElse("").toString).getOrElse(0f))
                }
              }
                 } else { log.error("Movie response not matched to the given article" + c) } 
            } catch {
              case ex: Exception => log.error("WS call setting failed: " + ex.getMessage)
            }
          }
        }
      }
      }

      def convertDate(input: String) = {
        try {
          if (input == null || input.equals(""))
            null
          else dfMovie.parse(input)
        } catch {
          case ex: Exception => null
        }

      }
	  //to convert string to float
	     def toFloat(input: String): Option[Float] = {
          try {
            Some(input.toFloat)
          } catch {
            case e: NumberFormatException => None
          }

        }
      }catch {
        case ex: Exception => log.error("WS call failed: " + ex.getMessage)
      }
    }
     case (artEntityList: HashMap[ArtVarGeb, StoreQtyArticleEntity], sid: String, startDate: String, endDate: String, currentDate: String,flag:Boolean , token:String) => {
       
       
        def getAvgJson = {
        artEntityList.map(ele => {
          s"""{
      "articleNo": ${ele._2.artNr},
      "variant": ${ele._2.varNr},
      "bundles": [
        {
           "bundleNo": ${ele._2.salesBdl}
        }
      ]
    }"""
        }).mkString(",")
      }

      val bodyObj = s"""
       {
  "consumer": "UFM",
  "country": "${RootApp.country.toUpperCase()}",
  "salesLine": "${RootApp.sl.toUpperCase()}",
  "locationId": [${sid}],
  "articles": [
    """ + getAvgJson + s"""
  ],
  "dataGroups": [
   {
      "dataGroup": "SYST"
    },
   {
      "dataGroup": "OPOR",
      "deliveryDateRange": {
        "startDate": "${startDate}",
        "endDate": "${endDate}"
      }
    },
    {
      "dataGroup": "MODE",
      "bookingDate": "${currentDate}"
    },
    {
     "dataGroup": "STRD"
    }
  ]
}
       """
 try{
     if(RootApp.considerMovieIdam.equalsIgnoreCase("J")){
      val post = new HttpPost(RootApp.movieNewURL)
      val client = new DefaultHttpClient
      val entity = new ByteArrayEntity(bodyObj.getBytes("UTF-8"))
      entity.setContentType("application/json")
      entity.setContentEncoding("UTF-8")
      post.setHeader(new BasicHeader("Authorization", s"Bearer $token"))
      post.setEntity(entity);
      val res = client.execute(post)
      val result = EntityUtils.toString(res.getEntity());
      val jsonObj = parse(result.mkString)
      val country = (jsonObj \\ "stockDetails")
     if (!country.children.isEmpty) {
        implicit val orderInfo = country.extract[Array[Country]]
        orderInfo.foreach { c =>
          {
            try {
              artEntityList.map(_._2).filter(ele => Option(ele.artNr) == c.articleNo && Option(ele.varNr) == c.variant && Option(ele.salesBdl) == c.bundleNo).headOption match {
                case Some(artEntity) => {
                  for (openOrders <- c.openOrders) {
                    
                    val openOrd=SQOpenOrderArticleEntity(artEntity.sortGrpNr,
                      artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      "",
                      0,
                      convertDate(openOrders.orderDate.getOrElse("")),
                      convertDate(openOrders.deliveryDate.getOrElse("")),
                      0f,
                      openOrders.quantity.getOrElse(0f),
                      0,
                      openOrders.orderNumber.getOrElse("0").toLong,
                      "",
                      "",
                      0)
                      openOrd.skuBdl=artEntity.salesBdl.toString()                      
                    artEntity.extraOpenOrdersList += openOrd
                  }
                  
                artEntity.openOrdersList.++=(artEntity.extraOpenOrdersList)
                 
                }
                case None => log.error("Movie response not matched to the given article" + c)
              }
            } catch {
              case ex: Exception => log.error("WS call setting failed: " + ex.getMessage)
            }
          }
        }
      }
     }
     else{
        val post = new HttpPost(RootApp.movieURL)
      val client = new DefaultHttpClient
      val entity = new ByteArrayEntity(bodyObj.getBytes("UTF-8"))
      entity.setContentType("application/json")
      entity.setContentEncoding("UTF-8")
      post.setEntity(entity);
      val res = client.execute(post)
      val result = EntityUtils.toString(res.getEntity());
      val jsonObj = parse(result.mkString)
      val country = (jsonObj \\ "stockDetails")
     if (!country.children.isEmpty) {
        implicit val orderInfo = country.extract[Array[Country]]
        orderInfo.foreach { c =>
          {
            try {
              artEntityList.map(_._2).filter(ele => Option(ele.artNr) == c.articleNo && Option(ele.varNr) == c.variant && Option(ele.salesBdl) == c.bundleNo).headOption match {
                case Some(artEntity) => {
                  for (openOrders <- c.openOrders) {
                    
                    val openOrd=SQOpenOrderArticleEntity(artEntity.sortGrpNr,
                      artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      "",
                      0,
                      convertDate(openOrders.orderDate.getOrElse("")),
                      convertDate(openOrders.deliveryDate.getOrElse("")),
                      0f,
                      openOrders.quantity.getOrElse(0f),
                      0,
                      openOrders.orderNumber.getOrElse("0").toLong,
                      "",
                      "",
                      0)
                      openOrd.skuBdl=artEntity.salesBdl.toString()                      
                    artEntity.extraOpenOrdersList += openOrd
                  }
                  
                artEntity.openOrdersList.++=(artEntity.extraOpenOrdersList)
                 
                }
                case None => log.error("Movie response not matched to the given article" + c)
              }
            } catch {
              case ex: Exception => log.error("WS call setting failed: " + ex.getMessage)
            }
          }
        }
      }
     }
       def convertDate(input: String) = {
        try {
          if (input == null || input.equals(""))
            null
          else dfMovie.parse(input)
        } catch {
          case ex: Exception => null
        }

      }
	  //to convert string to float
	     def toFloat(input: String): Option[Float] = {
          try {
            Some(input.toFloat)
          } catch {
            case e: NumberFormatException => None
          }

        }
      }catch {
        case ex: Exception => log.error("WS call failed: " + ex.getMessage)
      }
      
 }
     case (artEntityList: ListBuffer[(ArtVarGeb, StoreQtyArticleEntity)] ,sid:String , token:String) => {
     val currentDatee = new Date()
     val dfMoive = new SimpleDateFormat("yyyyMMdd")
     val calendar = Calendar.getInstance()
     calendar.setTime(currentDatee) // Set to current date
     calendar.add(Calendar.DAY_OF_MONTH, -1) // Subtract 1 day
     val yesterdayDate = calendar.getTime // Get yesterday's date
     // Format yesterday's date
     val formattedYesterday = dfMoive.format(yesterdayDate)
     var startDate = ""
     val sidbkz = storeQtyGlue.getBKZ(sid.toInt)
     
      def getAvgJson = {
        artEntityList.map(ele => {
         
         
          val temp = ele._2.artDesc.split("-").mkString("")
          startDate = temp
          
          s"""{
      "articleNo": ${ele._2.artNr},
      "variant": ${ele._2.varNr},
      "bundles": [
        {
           "bundleNo": ${ele._2.gebiNr}
        }
      ]
    }"""
        }).mkString(",")
      }

      val bodyObj = s"""
       {
  "consumer": "UFM",
  "country": "${RootApp.country.toUpperCase()}",
  "salesLine": "MCC",
  "locationId": [${sidbkz}],
  "articles": [
    """ + getAvgJson + s"""
  ],
  "dataGroups": [
   {
      "dataGroup": "SYST"
    },
   {
      "dataGroup": "OPOR",
      "deliveryDateRange": {
        "startDate": "${startDate}",
        "endDate": "${startDate}"
      }
    },
    {
      "dataGroup": "MODE",
      "bookingDate": "${formattedYesterday}"
    },
    {
     "dataGroup": "STRD"
    }
  ]
}
       """
     
     
      try{
      if(RootApp.considerMovieIdam.equalsIgnoreCase("J")){
      val post = new HttpPost(RootApp.movieNewURL)
      val client = new DefaultHttpClient
      val entity = new ByteArrayEntity(bodyObj.getBytes("UTF-8"))
      entity.setContentType("application/json")
      entity.setContentEncoding("UTF-8")
      post.setHeader(new BasicHeader("Authorization", s"Bearer $token"))
      post.setEntity(entity);
      val res = client.execute(post)
      val result = EntityUtils.toString(res.getEntity());
      val jsonObj = parse(result.mkString)
      val country = (jsonObj \\ "stockDetails")
      if (!country.children.isEmpty) {
        implicit val orderInfo = country.extract[Array[Country]]
        orderInfo.foreach { c =>
          {
            try {
              val artEntity = artEntityList.map(_._2).filter(ele => Option(ele.artNr) == c.articleNo && Option(ele.varNr) == c.variant && Option(ele.gebiNr) == c.bundleNo)
                if (artEntity != null) {
                  artEntity.foreach { artEntity =>
                    {
                  for (openOrders <- c.openOrders) {
                    
                    val openOrder= SQOpenOrderArticleEntity(artEntity.sortGrpNr,
                      artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      "",
                      0,
                      convertDate(openOrders.orderDate.getOrElse("")),
                      convertDate(openOrders.deliveryDate.getOrElse("")),
                      0f,
                      openOrders.quantity.getOrElse(0f),
                      0,
                      openOrders.orderNumber.getOrElse("0").toLong,
                      "",
                      "",
                      0)
                      openOrder.skuBdl=artEntity.skuBdl.toString
                      artEntity.openOrdersList +=openOrder
                  }
                  for (systemStock <- c.systemStock) {
                    artEntity.moveWSHistoryEntity += SQMoveHistoryEntity(artEntity.sortGrpNr,
                      artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      0f,
                      lastRecipe = (convertDate(systemStock.lastGRDate.getOrElse(null)),
                        c.movementDetails.systemStock.GR.getOrElse(0f).toFloat),
                      lastStockCorr = (convertDate(systemStock.lastSCDate.getOrElse(null)),
                        c.movementDetails.systemStock.SC.getOrElse(0f).toFloat),
                      lastSales = (convertDate(systemStock.lastSalesDate.getOrElse(null)),
                        c.movementDetails.systemStock.SALES.getOrElse(0f).toFloat))
                  }

                  artEntity.stockSummaryEntity = SQStockSummaryEntity(c.stockSummary.availableStock.getOrElse(0f),
                    c.stockSummary.blockedStock.getOrElse(0f),
                    c.stockSummary.normalStock.getOrElse(0f),
                    c.stockSummary.markDownStock.getOrElse(0f),
                    c.stockSummary.reservation.getOrElse(0f),
                    c.stockSummary.systemStock.getOrElse(0f))
                  //_storeSales
                  artEntity.storeStock_=(c.stockSummary.availableStock.getOrElse(0f))
                  artEntity.storeSales_=(c.movementDetails.systemStock.SALES.getOrElse(0f).toFloat)
          artEntity.dms_=(toFloat(c.stockRelatedData.dailyMeanSales.getOrElse("").toString).getOrElse(0f))
                artEntity.selloutDetailsEntity += SelloutDetailsEntity(artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      sid.toInt,
                       c.stockSummary.markDownStock.getOrElse(0f),
                       c.movementDetails.markDownStock.SALES.getOrElse(0f).abs.toFloat,
                       artEntity.subSysNr)
                }
                    if(artEntity.selloutDetailsEntity!=null){
                     storeQtyGlue.doUpdateMarkDown(artEntity.selloutDetailsEntity.filter { ele => ele.markDownStock > 0f })
                     storeQtyGlue.doUpdateMarkDownSales(artEntity.selloutDetailsEntity.filter { ele => ele.markDownStockSales > 0f })
                    } 
              }
                   
                 } else { log.error("Movie response not matched to the given article" + c) } 
            } catch {
              case ex: Exception => log.error("WS call setting failed: " + ex.getMessage)
            }
          }
        }
      }
      }
      else{
      val post = new HttpPost(RootApp.movieURL)
      val client = new DefaultHttpClient
      val entity = new ByteArrayEntity(bodyObj.getBytes("UTF-8"))
      entity.setContentType("application/json")
      entity.setContentEncoding("UTF-8")
      post.setEntity(entity);
      val res = client.execute(post)
      val result = EntityUtils.toString(res.getEntity());
      val jsonObj = parse(result.mkString)
      val country = (jsonObj \\ "stockDetails")
      if (!country.children.isEmpty) {
        implicit val orderInfo = country.extract[Array[Country]]
        orderInfo.foreach { c =>
          {
            try {
              val artEntity = artEntityList.map(_._2).filter(ele => Option(ele.artNr) == c.articleNo && Option(ele.varNr) == c.variant && Option(ele.gebiNr) == c.bundleNo)
                if (artEntity != null) {
                  artEntity.foreach { artEntity =>
                    {
                  for (openOrders <- c.openOrders) {
                    
                    val openOrder= SQOpenOrderArticleEntity(artEntity.sortGrpNr,
                      artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      "",
                      0,
                      convertDate(openOrders.orderDate.getOrElse("")),
                      convertDate(openOrders.deliveryDate.getOrElse("")),
                      0f,
                      openOrders.quantity.getOrElse(0f),
                      0,
                      openOrders.orderNumber.getOrElse("0").toLong,
                      "",
                      "",
                      0)
                      openOrder.skuBdl=artEntity.skuBdl.toString
                      artEntity.openOrdersList +=openOrder
                  }
                  for (systemStock <- c.systemStock) {
                    artEntity.moveWSHistoryEntity += SQMoveHistoryEntity(artEntity.sortGrpNr,
                      artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      0f,
                      lastRecipe = (convertDate(systemStock.lastGRDate.getOrElse(null)),
                        c.movementDetails.systemStock.GR.getOrElse(0f).toFloat),
                      lastStockCorr = (convertDate(systemStock.lastSCDate.getOrElse(null)),
                        c.movementDetails.systemStock.SC.getOrElse(0f).toFloat),
                      lastSales = (convertDate(systemStock.lastSalesDate.getOrElse(null)),
                        c.movementDetails.systemStock.SALES.getOrElse(0f).toFloat))
                  }

                  artEntity.stockSummaryEntity = SQStockSummaryEntity(c.stockSummary.availableStock.getOrElse(0f),
                    c.stockSummary.blockedStock.getOrElse(0f),
                    c.stockSummary.normalStock.getOrElse(0f),
                    c.stockSummary.markDownStock.getOrElse(0f),
                    c.stockSummary.reservation.getOrElse(0f),
                    c.stockSummary.systemStock.getOrElse(0f))
                  //_storeSales
                  artEntity.storeStock_=(c.stockSummary.availableStock.getOrElse(0f))
                  artEntity.storeSales_=(c.movementDetails.systemStock.SALES.getOrElse(0f).toFloat)
          artEntity.dms_=(toFloat(c.stockRelatedData.dailyMeanSales.getOrElse("").toString).getOrElse(0f))
                artEntity.selloutDetailsEntity += SelloutDetailsEntity(artEntity.artNr,
                      artEntity.varNr,
                      artEntity.gebiNr,
                      sid.toInt,
                       c.stockSummary.markDownStock.getOrElse(0f),
                       c.movementDetails.markDownStock.SALES.getOrElse(0f).abs.toFloat,
                       artEntity.subSysNr)
                }
                    if(artEntity.selloutDetailsEntity!=null){
                     storeQtyGlue.doUpdateMarkDown(artEntity.selloutDetailsEntity.filter { ele => ele.markDownStock > 0f })
                     storeQtyGlue.doUpdateMarkDownSales(artEntity.selloutDetailsEntity.filter { ele => ele.markDownStockSales > 0f })
                    } 
              }
                   
                 } else { log.error("Movie response not matched to the given article" + c) } 
            } catch {
              case ex: Exception => log.error("WS call setting failed: " + ex.getMessage)
            }
          }
        }
      }
      }

      def convertDate(input: String) = {
        try {
          if (input == null || input.equals(""))
            null
          else dfMovie.parse(input)
        } catch {
          case ex: Exception => null
        }

      }
    //to convert string to float
       def toFloat(input: String): Option[Float] = {
          try {
            Some(input.toFloat)
          } catch {
            case e: NumberFormatException => None
          }

        }
      }catch {
        case ex: Exception => log.error("WS call failed: " + ex.getMessage)
      }
    
      
     } 
    case _ => // nothing
   
  }
     

  //After successfully processed of all messages by all routees are killed through PoisonPill
  override def postStop(): Unit = {
    log.info("All routees are killed after successfully processed each of their messages: " + System.currentTimeMillis())
  }
}