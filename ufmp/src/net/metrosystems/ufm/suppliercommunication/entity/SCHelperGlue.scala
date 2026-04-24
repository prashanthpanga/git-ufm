package net.metrosystems.ufm.suppliercommunication.entity
import java.sql.{ PreparedStatement, SQLException, Connection, CallableStatement, ResultSet }
import java.math.{ BigDecimal, BigInteger }
import java.math.{ BigDecimal => JBigDecimal, BigInteger => JBigInteger }
import scala.collection.mutable.{ HashMap, ListBuffer }
import net.metrosystems.base.web.{ RootApp, RootAppConstants }
import net.metrosystems.ufm.generalparameter.entity.{ OrderReportsEntity, OrderReportsTabGlue }
import java.io.{ ByteArrayInputStream, InputStream, ByteArrayOutputStream, FileInputStream, BufferedWriter, IOException, OutputStreamWriter, OutputStream, File, FileOutputStream }
import java.text.SimpleDateFormat
import java.util.{ Locale, Calendar, Properties, Date, Collections }
import java.net.SocketException
import org.apache.commons.net.ftp.{ FTPClient, FTPReply }
import com.jcraft.jsch.{ JSchException, ChannelSftp, SftpException, UserInfo, JSch }
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import scala.collection.JavaConversions._
import net.metrosystems.ufm.common.util.UFMUtils
import scala.math.BigInt.javaBigInteger2bigInt
import javax.mail.internet.MimeUtility
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.generalparameter.entity.SteeringParamEntity
import net.metrosystems.ufm.suppliercommunication.email.{ DocumentHolder, EmailConstants, FWMessage, MailUtility, Message }
import net.metrosystems.ufm.suppliercommunication.entity.common.{ CurrencyEntity, SCCommonUtil }
import net.metrosystems.ufm.common.util.UFMUtils
import akka.actor.RootActorPath
import net.metrosystems.ufm.suppliercommunication.entity.common.{ FormaterUtil, SCComparators }
import java.math.RoundingMode
import org.apache.wicket.Session
import net.metrosystems.base.web.session.RootSession
import sun.misc.BASE64Decoder
import javax.crypto.{ CipherInputStream, Cipher }
import javax.crypto.spec.SecretKeySpec
import java.security.Key
import net.metrosystems.ufm.common.util.MRPUtils

@serializable
class SCHelperGlue(filterEnty: SCFilterEntity) extends DBGlue[SCEntity] {

  def defaultMapping = (rs: ResultSet) => SCEntity(rs.getInt("supNo"),
    rs.getString("supName"),
    rs.getString("supEmail"),
    rs.getString("supFaxCode"),
    rs.getString("supFax"),
    rs.getBoolean("supEdi"),
    rs.getString("addressStreet"),
    rs.getString("houseNumber"),
    rs.getString("postalCode"),
    rs.getString("city"),
    rs.getString("supComment"),
    rs.getString("ordNo"),
    rs.getString("dcNo"))

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: SCEntity) = {}
  def update(entity: SCEntity) = {}
  def loadAll = _load("", Nil)
lazy  val priceType:String=  getPriceType(filterEnty.puar)
  /**OrderArticles find where empties is there*/

  def findEmptiesForOrderArticles(ordArtLb: ListBuffer[OrderArticleEntity], country: String, con: Connection): ListBuffer[OrderArticleEntity] = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      val temporaryParamList = ListBuffer[ArtVarGeb]()
      val orderArticles = cleanEmptyArticles(ordArtLb)
      
      orderArticles.foreach(ele => {
        temporaryParamList.+=(ArtVarGeb(ele.articleNumber, ele.variantNumber, ele.bundleNumber))
      })
      val sequenceNumberToPassParameterList = getNextSequenceValue(paramIDQuery, con)
      saveTempParams(sequenceNumberToPassParameterList, temporaryParamList, con)
      log.debug("Find EmptiesForOrderArticles" + orderArticles)
      pStmt = con.prepareStatement(emptryOrdQuery)
      pStmt.setString(1, sequenceNumberToPassParameterList.toString())
      rs = pStmt.executeQuery()
      val emptyArticleData = ListBuffer[SCHelperEnity]()
      while (rs.next()) {
        val entity = SCHelperEnity()
        entity.articleNumber_=(rs.getInt("leerartnr"))
        entity.variantNumber_=(rs.getInt("leervar"))
        entity.bundleNumber_=(rs.getInt("leergebinr"))
        entity.quantityFactor_=(rs.getString("origmenge"))
      } //end of while

      val emptyArticleMap = HashMap[Int, OrderArticleEntity]()
      val paxdSupplierList = getPaxdSuppliers(con)

      orderArticles.foreach(ele => {
        emptyArticleData.foreach(emptyData => {
          if (emptyData.articleNumber != 0 && emptyData.variantNumber != 0 && emptyData.bundleNumber != 0) {
            if (ele.articleNumber == 0 && ele.bundleNumber == 0) {

              val orderArticleEmpty = OrderArticleEntity()
              orderArticleEmpty.articleNumber_=(emptyData.articleNumber)
              orderArticleEmpty.variantNumber_=(emptyData.variantNumber)
              orderArticleEmpty.bundleNumber_=(emptyData.bundleNumber)
              //Fix of EDI defect/problem (headerdate problem)!!!
              orderArticleEmpty.supplierNumber_=(ele.supplierNumber)
              //the order- / deliveryday has to be set also 
              orderArticleEmpty.deliveryDate = (ele.deliveryDate)
              orderArticleEmpty.orderDate_=(ele.orderDate)
              //calculate quantity of empty article by factor
              if (emptyData.quantityFactor != null && emptyData.quantityFactor == 1 && ele.actualBuyingPrice != null) {
                val emptyQuantity = Math.ceil(ele.actualBuyingPrice.doubleValue() / emptyData.quantityFactor.toDouble.doubleValue())
                orderArticleEmpty.actualBuyingPrice_=(new JBigDecimal(emptyQuantity))
              }
              orderArticleEmpty.dcNumber_=(ele.dcNumber)
              orderArticleEmpty.orderNumber_=(ele.orderNumber)
              orderArticleEmpty.emptyArticle = true
              //IM01773947
              orderArticleEmpty.actualBuyingPrice_=(new JBigDecimal("0"))
              // check if this empty article is from a PAXD Supplier
              orderArticleEmpty.paxd = false
              paxdSupplierList.foreach(ele => {
                if (ele != null && orderArticleEmpty.supplierNumber != null //IM01862494
                  && ele.equals(orderArticleEmpty.supplierNumber.longValue())) {
                  orderArticleEmpty.paxd = true
                  //break;
                }
              })
              var tmp: OrderArticleEntity = null

              if (orderArticleEmpty.orderNumber != null)
                tmp = emptyArticleMap.get(orderArticleEmpty.articleNumber + orderArticleEmpty.variantNumber + orderArticleEmpty.bundleNumber + orderArticleEmpty.dcNumber.toInt + orderArticleEmpty.orderNumber.intValue()).get
              else
                tmp = emptyArticleMap.get(orderArticleEmpty.articleNumber + orderArticleEmpty.variantNumber + orderArticleEmpty.bundleNumber + orderArticleEmpty.dcNumber.toInt).get

              if (tmp != null && tmp.actualBuyingPrice != null && orderArticleEmpty.actualBuyingPrice != null) {
                //tmp.actualBUBP_=(tmp.actualBUBP.add(orderArticleEmpty.actualBUBP))
                tmp.actualBuyingPrice_=(tmp.actualBuyingPrice.add(orderArticleEmpty.actualBuyingPrice))
              } else {
                if (orderArticleEmpty.orderNumber != null)
                  emptyArticleMap.put(orderArticleEmpty.articleNumber + orderArticleEmpty.variantNumber + orderArticleEmpty.bundleNumber + orderArticleEmpty.dcNumber.toInt + orderArticleEmpty.orderNumber.intValue(), orderArticleEmpty)
                else
                  emptyArticleMap.put(orderArticleEmpty.articleNumber + orderArticleEmpty.variantNumber + orderArticleEmpty.bundleNumber + orderArticleEmpty.dcNumber.toInt, orderArticleEmpty)
              }
            }
          }
        })
      })
      orderArticles.++(emptyArticleMap)

      deleteTemporaryParameter(con, sequenceNumberToPassParameterList)

      orderArticles
    } catch {
      case sqlE: SQLException => {
        log.error("findEmptiesForOrderArticles is failed:")
        throw sqlE
      }
      case e: Throwable => {
        log.error("findEmptiesForOrderArticles is failed:")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if(rs!=null)rs.close()
    }
  }

  /**Remove or Clean Empty Articles */

  def cleanEmptyArticles(orderArticles: ListBuffer[OrderArticleEntity]): ListBuffer[OrderArticleEntity] = {
    val cleanedArticleList = ListBuffer[OrderArticleEntity]()
    if (orderArticles != null) //{
     /* orderArticles.foreach(ele => {
        if (ele != null && !ele.emptyArticle) cleanedArticleList.+=(ele)
      })*/
      cleanedArticleList.++=(orderArticles.filter(!_.emptyArticle))
    //}
    cleanedArticleList
  }

  /**Get Next Sequence Value */

  def getNextSequenceValue(query: String, con: Connection): Long = {
    var seq: Long = -1
    var pstmt: PreparedStatement = null

    try {
      if (con != null) {
        pstmt = con.prepareStatement(query)
        var rs = pstmt.executeQuery()
        if (rs.next()) seq = rs.getLong("req_seq")
      }
    } catch {
      case sqlE: SQLException => {
        log.error("GetTempTableSequence is failed:")
        throw sqlE
      }
      case e: Throwable => {
        log.error("GetTempTableSequence is failed:")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of finally

    seq
  } //end of getNextSequenceValue

  /**
   * To save the TempParams
   */

  def saveTempParams(paramID: Long, liTempParam: ListBuffer[ArtVarGeb], con: Connection) = {
    var pStmt: PreparedStatement = null
    try {
      if (liTempParam == null || liTempParam.size <= 0) {
        /**check with legacy and implement*/
      } else {
        pStmt = con.prepareStatement(insertTempQry)
        for (tempParam <- liTempParam) {
          pStmt.setLong(1, getNextSequenceValue(tempParamIDQuery, con))
          pStmt.setLong(2, paramID)
          pStmt.setLong(3, tempParam.artNo)
          pStmt.setLong(4, tempParam.varNo)
          pStmt.setLong(5, tempParam.gebNo)
          pStmt.executeUpdate()
        } //end of for.			
      }
    } catch {
      case sqlE: SQLException => {
        log.error("saveTempParams is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("saveTempParams is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } //end of saveCuttOffTimes

  /**Get deleteTemporaryParameter by using seqNumber */

  def deleteTemporaryParameter(con: Connection, seqNumber: Long) = {
    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(deleteTempQry)
      log.debug("deleteTemporaryParameter() : delete from ZB_T_TEMP_PARAMETER t where t.PARAMETER_ID = ")
      pStmt.setLong(1, seqNumber)
      pStmt.executeUpdate()
    } catch {
      case sqlE: SQLException => {
        log.error("deleteTemporaryParameter() operation is  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("deleteTemporaryParameter() operation is failed")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } //end of deleteTemporaryParameter

  /**Get The PAXD Supplier from List*/

  def getPaxdSuppliers(con: Connection): ListBuffer[String] = {
    var seq: Long = -1
    var pstmt: PreparedStatement = null
    var rs : java.sql.ResultSet = null
    val paxdList = ListBuffer[String]()
    try {
      if (con != null) {
        pstmt = con.prepareStatement(paxdSupplr)
        log.debug("Get PaxdSuppliers " + paxdList)
        rs = pstmt.executeQuery()
        while (rs.next()) paxdList.+=(rs.getString("supplr"))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("GetTempTableSequence is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("GetTempTableSequence is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of try

    paxdList
  } //end of getPaxdSuppliers

  /**  Find Additional Order Article Data from List Buffer*/

  def findAdditionalOrderArticleData(orderArticles: ListBuffer[OrderArticleEntity], supplierNumber: JBigInteger, dcNr: Int, onlyForEmpties: Boolean, orderDate: Date, slHierarchyNumber: Int, slNumber: Integer, deliveryDate: Date, onlyPriceUpdate: Boolean, currencyInfo: CurrencyEntity, orderType: String, con: Connection): ListBuffer[OrderArticleEntity] = {
    try {
      var supplierCurrencyInfo = currencyInfo
      if(supplierCurrencyInfo == null){
      supplierCurrencyInfo = SCCommonUtil.findCurrencyInformation(supplierNumber.toLong, con)
      }
      val (ordDate,delDate) = if(orderArticles != null && !orderArticles.isEmpty()){
        ((orderDate == null) match {
        case true => orderArticles.head.getOrderDate()
        case false => orderDate
      },
        (deliveryDate == null) match {
        case true => orderArticles.head.getDeliveryDate()
        case false => deliveryDate
      })
      } else{
        log.info("No additional Article data found for supplier "+supplierNumber +" in findAdditionalOrderArticleData call")
        (orderDate,deliveryDate)
      }

      val temporaryParamList = ListBuffer[ArtVarGeb]()
      orderArticles.foreach(ele => {
        temporaryParamList.+=(ArtVarGeb(ele.articleNumber, ele.variantNumber, ele.bundleNumber))
      })

      val sequenceNumberToPassParameterList = getNextSequenceValue(paramIDQuery, con)
      saveTempParams(sequenceNumberToPassParameterList, temporaryParamList, con)

      val orGlue = new OrderReportsTabGlue()
      var actualParamConfig = orGlue.loadOrderReportsParam()

      val nbpSuppliers = ListBuffer[JBigInteger]()
      nbpSuppliers.+=(supplierNumber)
      var priceOnOrders = false
      var isBUBPShown = false
      var isMrpShown = false

      if (actualParamConfig.priceOnOrders == true && onlyPriceUpdate != true) {
        try {
          var nbpOnOrders = findNBPOnOrdersForSuppliers(nbpSuppliers, JBigInteger.valueOf(slHierarchyNumber), ordDate, con)
         val druke_reke =  if (nbpOnOrders.get(supplierNumber.toInt) != None) nbpOnOrders.get(supplierNumber.toInt).get else 0
         druke_reke match {case 0 => priceOnOrders = false; 
         case 1 => priceOnOrders = true; isBUBPShown = true; 
         case 2=> priceOnOrders = true; isBUBPShown = true; isMrpShown = true ; 
         case 3 => priceOnOrders = true; isMrpShown = true ; 
         case _ => }
         
          //priceOnOrders =  if (nbpOnOrders.get(new JBigInteger(supplierNumber.toString)) != None) nbpOnOrders.get(new JBigInteger(supplierNumber.toString)).get else false
        } catch {
          case e: Exception => log.info("nbpOnOrders for supplier:"+supplierNumber+" is not found in findAdditionalOrderArticleData call");priceOnOrders = true; isBUBPShown = true;isMrpShown = true
        }
      }
      if (onlyPriceUpdate == true) {priceOnOrders = true;isBUBPShown = true;isMrpShown = true}

      val articleMainData = ListBuffer[SCHelperEnity]()
      val articleMLDescriptionData = ListBuffer[SCHelperEnity]()
      val articleBuyingPriceData = ListBuffer[SCHelperEnity]()
      val articleEANData = ListBuffer[SCHelperEnity]()
      val articleSupplierData = ListBuffer[SCHelperEnity]()
      val subsysArticleData = ListBuffer[SCHelperEnity]()
      val promoIdArticleData = ListBuffer[SCHelperEnity]()
      var mlData = HashMap[String, SCHelperEnity]()
 
      val dcHierlfd = getDcHierlfd(dcNr, con)
      prepareAdditionalData(articleMainData, articleMLDescriptionData, articleBuyingPriceData, articleEANData,
        articleSupplierData, subsysArticleData, promoIdArticleData, slHierarchyNumber, ordDate,
        sequenceNumberToPassParameterList, supplierNumber, dcHierlfd, delDate, priceOnOrders, mlData, orderType, con)

      orderArticles.foreach(ordArtele => {
        if (priceOnOrders && isBUBPShown) {
          articleBuyingPriceData.foreach(ele => {
            /**check avg is equal or not*/
            if (ordArtele.articleNumber == ele.articleNumber && ordArtele.variantNumber == ele.variantNumber && !ordArtele.emptyArticle) {
              var foreignBuyingPrice: Double = 0
              var oldForeignBuyingPrice: Double = 0
               var price=0f
                 if((ele.actualBuyingPrice !=null)&&(ordArtele.actualBuyingPrice!=null)&&(ordArtele.actualBuyingPrice==ele.actualBuyingPrice))
                price=ele.actualBuyingPrice.floatValue()
                else{
                  if ((ordArtele.actualBuyingPrice != null) && (ordArtele.actualBuyingPrice.floatValue() > 0.0)) {
                    price=ordArtele.actualBuyingPrice.floatValue()
                  }else{
                    if(ele.actualBuyingPrice!=null){
                    price=ele.actualBuyingPrice.floatValue()
                  }
                  }
                } 
                
              var strHierLfd=0
              
              
            if(priceType.equalsIgnoreCase(RootAppConstants.BUBP)){
               
                ordArtele.actualBuyingPrice_=( new BigDecimal(price))
                ele.actualBuyingPrice_=(new BigDecimal(price))
            }
                 else{                
                     strHierLfd=RootApp.vl_HierLfd
                    ordArtele.actualBuyingPrice_=(  new BigDecimal (getNBPnNNBP(ordArtele.articleNumber, ordArtele.variantNumber, ordArtele.bundleNumber,ordDate ,supplierNumber.intValue() , ordArtele.dcNumber, price, strHierLfd, if(ordArtele.actualQuantity!=null)ordArtele.actualQuantity.intValue() else 0, "Log",delDate)))
                     ele.actualBuyingPrice= ordArtele.actualBuyingPrice
                 }
              if (filterEnty.ordType != "DSD" && (ordArtele.actualBuyingPrice == null || ordArtele.actualBuyingPrice == BigDecimal.ZERO)) {
                ordArtele.actualBuyingPrice_=(ele.actualBuyingPrice)

                //Eintrittskriterium fuer Ermittlung des Fremd-Preises
                if (actualParamConfig.printForeignCorrency == true || actualParamConfig.printTotalOrderValue == true) {

                  if (ele.actualBuyingPrice != null && supplierCurrencyInfo != null && supplierCurrencyInfo.localeInForeignCurrencyFactor != null && BigDecimal.ZERO.compareTo(supplierCurrencyInfo.localeInForeignCurrencyFactor) < 0) {
                    foreignBuyingPrice = ele.actualBuyingPrice.doubleValue() * supplierCurrencyInfo.localeInForeignCurrencyFactor.doubleValue()
                  }
                }
              } else {
                //Eintrittskriterium fuer Ermittlung des Fremd-Preises
                if (actualParamConfig.printForeignCorrency == true || actualParamConfig.printTotalOrderValue == true) {
                  if (supplierCurrencyInfo != null && supplierCurrencyInfo.localeInForeignCurrencyFactor != null && BigDecimal.ZERO.compareTo(supplierCurrencyInfo.localeInForeignCurrencyFactor) < 0) {
                    foreignBuyingPrice = ordArtele.actualBuyingPrice.doubleValue() * supplierCurrencyInfo.localeInForeignCurrencyFactor.doubleValue()

                    if (ordArtele.oldBuyingPrice != null) {
                      oldForeignBuyingPrice = ordArtele.oldBuyingPrice.doubleValue() * supplierCurrencyInfo.localeInForeignCurrencyFactor.doubleValue()
                    }
                  }
                }
              }
              if (foreignBuyingPrice != 0) ordArtele.foreignBuyingPrice_=(new JBigDecimal(foreignBuyingPrice))
              if (oldForeignBuyingPrice != 0) ordArtele.oldBuyingPrice_=(new JBigDecimal(oldForeignBuyingPrice))
            }
          })
        } else {
          ordArtele.actualBuyingPrice_=(null)
        }
        
         if (!(priceOnOrders  && isMrpShown)) ordArtele.MRPPrice_=(null)

        if ((onlyForEmpties == true && ordArtele.emptyArticle == true) || onlyForEmpties == false) {
          articleMainData.foreach(artMainele => {
            if (ordArtele.avg == artMainele.avg) {
              if (artMainele.articleDescription != null && artMainele.articleDescription.length() >= 40)
                ordArtele.articleDescription_=(artMainele.articleDescription.substring(0, 39))
              else
                ordArtele.articleDescription_=(artMainele.articleDescription)
              ordArtele.variantDescription_=(artMainele.variantDescription)
              ordArtele.bundleDescriptionIntPart_=(artMainele.bundleDescriptionIntPart)
              ordArtele.bundleDescriptionStringPart_=(artMainele.bundleDescriptionStringPart)
              ordArtele.bundleDescriptionCombined_=(artMainele.bundleDescriptionCombined)
            }

          })
          
          
          var mldFound = false
          var key = ordArtele.articleNumber + ":" + ordArtele.variantNumber
          val mlDescription = if (mlData.contains(key)) {
            mldFound = true
            mlData.get(key).get
          }else {
            log.debug("No Key found")
            null
          }
          if (mldFound) {
            if (ordArtele.articleNumber == mlDescription.articleNumber && mlDescription.articleDescription != null
              && !mlDescription.articleDescription.isEmpty() && !mlDescription.articleDescription.equalsIgnoreCase("n.a.")) {
              if (mlDescription.articleDescription.size >= 40)
                ordArtele.articleDescriptionForeign_=(mlDescription.articleDescription.substring(0, 39))
              else
                ordArtele.articleDescriptionForeign_=(mlDescription.articleDescription)
            }
            if (ordArtele.articleNumber == mlDescription.articleNumber && ordArtele.variantNumber == mlDescription.variantNumber
              && mlDescription.variantDescriptionForeign != null && !mlDescription.variantDescriptionForeign.isEmpty() && !mlDescription.variantDescriptionForeign.equalsIgnoreCase("n.a.")) {
              ordArtele.variantDescriptionForeign_=(mlDescription.variantDescriptionForeign)
            }
          }
          ordArtele.setBuyingEAN(getArticleEANData(articleEANData, ordArtele))
          val suplrPosandArtNo = getSuplrPosandArtNo(articleSupplierData, ordArtele)
          ordArtele.supplierPosition_=(suplrPosandArtNo.supplierPosition)
          
          ordArtele.supplierArticleNumber_=(suplrPosandArtNo.supplierArticleNumber)

          var supplierNum = supplierNumber
          if (supplierNum == null) supplierNum = new JBigInteger(ordArtele.supplierNumber.toString())
          val suppliers = ListBuffer[JBigInteger]()

          suppliers.+=(supplierNum)

          /**Get the Order Factor using the DC number*/
          val orderFactor = findMOQMultipleForArticleSuppliers(ordArtele.articleNumber, ordArtele.variantNumber, ordArtele.bundleNumber, ordArtele.supplierNumber, con)
          if (orderType.equalsIgnoreCase(RootAppConstants.DSD_TYP)) {
            /**Only DSD orders set this information*/
            ordArtele.moq_=(orderFactor._1) //need to check in DSD case
            ordArtele.multiple_=(orderFactor._2) 
            ordArtele.moqDC_=(orderFactor._1)
            ordArtele.multipleDC_=(orderFactor._2)
            
          } else {
            ordArtele.moq_=(orderFactor._1)
            ordArtele.multiple_=(orderFactor._2)
          }
        }
        /**Get the MOQ using the DC number*/
        if (ordArtele.dcNumber != 0) {
          val moq = findMOQMultipleForArticleSuppliers(ordArtele.articleNumber, ordArtele.variantNumber, ordArtele.bundleNumber, ordArtele.dcNumber, con)
          ordArtele.moqDC_=(moq._1)
          ordArtele.multipleDC_=(moq._2)
        }

        ordArtele.subsysArticleNumber_=(getSubsysArticleData(subsysArticleData, ordArtele))

        ordArtele.promotionID_=(getPromotionArticleData(promoIdArticleData, ordArtele))

        /**Set the combined AVB value*/
        ordArtele.combinedAVB_=(ordArtele.calculateCombinedAVB())

      })
      deleteTemporaryParameter(con, sequenceNumberToPassParameterList)

      orderArticles
    } catch {
      case sqlE: SQLException => {
        log.error("findAdditionalOrderArticleData is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("findAdditionalOrderArticleData is failed")
        throw e
      }
    } finally {

    }
  }
  /**  Prepare Additional Data from*/

  def prepareAdditionalData(articleMainData: ListBuffer[SCHelperEnity], articleMLDescriptionData: ListBuffer[SCHelperEnity], articleBuyingPriceData: ListBuffer[SCHelperEnity], articleEANData: ListBuffer[SCHelperEnity],
    articleSupplierData: ListBuffer[SCHelperEnity], subsysArticleData: ListBuffer[SCHelperEnity], promoIdArticleData: ListBuffer[SCHelperEnity], slHierarchyNumber: Int, orderDate: Date, sequenceNumberToPassParameterList: Long,
    supplierNumber: JBigInteger, dcHierlfd:Int, deliveryDate: Date, priceOnOrders: Boolean, mlData: HashMap[String, SCHelperEnity], orderType: String, con: Connection) = {

    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      pStmt = con.prepareStatement(dbLinkQuery)
      log.debug("Prepare AdditionalData" + dbLinkQuery)
      pStmt.setInt(1, slHierarchyNumber)
      pStmt.setDate(2, DateUtil.toSqlDate(orderDate))
      var dbLink: String = null
      rs = pStmt.executeQuery()
      if (rs.next()) {
        dbLink = rs.getString("dbLink")
      } //end of while

      pStmt = con.prepareStatement(artMainData)
      log.debug("Prepare AdditionalData" + artMainData)
      val selDate = DateUtil.toSqlDate(getDateBasedOnType(orderDate,deliveryDate))
      pStmt.setDate(1, selDate)
      pStmt.setDate(2, selDate)
      pStmt.setDate(3, selDate)
      pStmt.setLong(4, sequenceNumberToPassParameterList)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val entity = SCHelperEnity()
        entity.articleNumber_=(rs.getInt("art_nr"))
        entity.variantNumber_=(rs.getInt("var"))
        entity.bundleNumber_=(rs.getInt("gebi_nr"))
        entity.articleDescription_=(rs.getString("art_bez"))
        entity.variantDescription_=(rs.getString("var_bez"))
        if (rs.getString("gebi") != null) entity.bundleDescriptionIntPart_=(rs.getInt("gebi"))
        if (rs.getString("uc4_verp_art") != null) entity.bundleDescriptionStringPart_=(rs.getString("uc4_verp_art"))
        if (rs.getString("gebi") != null && rs.getString("uc4_verp_art") != null) entity.bundleDescriptionCombined_=(rs.getInt("gebi") + "    " + rs.getString("uc4_verp_art"))
        articleMainData.+=(entity)
      } //end of while

      /*
       * New parameter PRINT_ART_DESC_IN_LOCAL_AND_ENG is introduced to control weather 
       * foreign language art desc should be shown be shown or not in order report
       * */
      if(RootApp.printArtDescInLocalAndEng == "J"){
      val (language: String, country: String) = RootApp.defaultLocale.replace("_", "").splitAt(2)
      pStmt = con.prepareStatement(artMLDesc)
      pStmt.setBigDecimal(1, new JBigDecimal(supplierNumber))
      pStmt.setString(2, country)
      pStmt.setLong(3, sequenceNumberToPassParameterList)
      rs = pStmt.executeQuery()

      /**
       * The multilanguage description data can be in supplier language or ENG
       * we have to show the ENG language description only if description is is not present in supplier language
       * so we put the article descriptions in both languages in a hashmap and retrive as per priority
       */

      if (isMdPlus(con)) {
        while (rs.next()) {
          val entity = SCHelperEnity()
          entity.articleNumber_=(rs.getInt("art_nr"))
          entity.variantNumber_=(rs.getInt("var"))
          entity.articleDescription_=(rs.getString("art_bez"))
          entity.artDesInSuppLanguage_=(rs.getString("supplier_lang"))
          entity.describedLanguage_=(rs.getString("desc_lang"))
          if (rs.getString("groessen_text") != null && rs.getString("groessen_text").equalsIgnoreCase("n.a.")) entity.variantDescriptionForeign_=(rs.getString("sorten_text") + " " + rs.getString("groessen_text"))
          else entity.variantDescriptionForeign_=(rs.getString("sorten_text"))
          if (rs.getString("supplier_country") != country) {
            mlData.+=(entity.articleNumber + ":" + entity.variantNumber -> entity)
          }
          articleMLDescriptionData.+=(entity)
        } //end of while
      }
      }

      val selectionDate = calculateSelectionDate(orderDate, deliveryDate, true, supplierNumber, orderType, con)

      if (priceOnOrders == true) {
        if(RootApp.considerMRP){
          log.debug("bubpForMRPArticlesQuery :" + bubpForMRPArticlesQuery)
          pStmt = con.prepareStatement(bubpForMRPArticlesQuery)
          pStmt.setBigDecimal(1, new JBigDecimal(supplierNumber))
          pStmt.setInt(2, dcHierlfd)
          pStmt.setDate(3, DateUtil.toSqlDate(selectionDate))
          pStmt.setLong(4, sequenceNumberToPassParameterList)
          rs = pStmt.executeQuery()
          while(rs.next()){
          val entity = SCHelperEnity()
          entity.articleNumber_=(rs.getInt("art_nr"))
          entity.variantNumber_=(rs.getInt("var"))
          entity.actualBuyingPrice_=(rs.getBigDecimal("ek_preis"))
          articleBuyingPriceData.+=(entity)
          }
        }else{
        pStmt = con.prepareStatement(artBuyPriceQry)
        pStmt.setDate(1, DateUtil.toSqlDate(selectionDate))
        pStmt.setLong(2, sequenceNumberToPassParameterList)
        pStmt.setBigDecimal(3, new JBigDecimal(supplierNumber))
        rs = pStmt.executeQuery()
        while (rs.next()) {
          val entity = SCHelperEnity()
          entity.articleNumber_=(rs.getInt("art_nr"))
          entity.variantNumber_=(rs.getInt("var"))
          entity.actualBuyingPrice_=(rs.getBigDecimal("stgrp_eur"))
          articleBuyingPriceData.+=(entity)
        }
       }
      }

      pStmt = con.prepareStatement(artvarEanQry)
      pStmt.setLong(1, sequenceNumberToPassParameterList)
      pStmt.setBigDecimal(2, new JBigDecimal(supplierNumber))
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val entity = SCHelperEnity()
        entity.articleNumber_=(rs.getInt("art_nr"))
        entity.variantNumber_=(rs.getInt("var"))
        entity.bundleNumber_=(rs.getInt("gebi_nr"))
        val buyingEAN: JBigInteger = if (rs.getString("ean") != null) new JBigInteger(rs.getString("ean")) else null
        entity.buyingEAN_=(buyingEAN)
        articleEANData.+=(entity)
      }

      pStmt = con.prepareStatement(artSuplrParamQry)
      pStmt.setLong(1, sequenceNumberToPassParameterList)
      pStmt.setBigDecimal(2, new JBigDecimal(supplierNumber))
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val entity = SCHelperEnity()
        entity.articleNumber_=(rs.getInt("art_nr"))
        entity.variantNumber_=(rs.getInt("var"))
        entity.bundleNumber_=(rs.getInt("gebi_nr"))
        entity.supplierPosition_=(rs.getInt("lief_pos_nr"))
        entity.supplierArticleNumber_=(rs.getString("art_nr_lief"))
        articleSupplierData.+=(entity)
      }

      val slHierarchyNum = if (slHierarchyNumber != 0) slHierarchyNumber else RootApp.vl_HierLfd

      val queryString = new StringBuffer()
      queryString.append(subsysArtQry1)
      pStmt = con.prepareStatement(queryString.toString())
      pStmt.setDate(1, DateUtil.toSqlDate(orderDate))
      pStmt.setInt(2, RootApp.vl_HierLfd)
      pStmt.setLong(3, sequenceNumberToPassParameterList)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val entity = SCHelperEnity()
        val subSysArtNr = rs.getString("subsys_art_nr")
        entity.subsysArticleNumber = (if (subSysArtNr != null) new JBigInteger(subSysArtNr) else null)
        entity.articleNumber_=(rs.getInt("int_param_1"))
        entity.variantNumber_=(rs.getInt("int_param_2"))
        entity.bundleNumber_=(rs.getInt("int_param_3"))

        subsysArticleData.+=(entity)
      }
      pStmt = con.prepareStatement(promoArtQry)
      pStmt.setInt(1, slHierarchyNum)
      pStmt.setDate(2, DateUtil.toSqlDate(deliveryDate))
      pStmt.setLong(3, sequenceNumberToPassParameterList)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        val entity = SCHelperEnity()
        val promoId = rs.getString("promo_id_sl")
        if (promoId != null) entity.promotionID = (new JBigInteger(promoId))
        entity.articleNumber_=(rs.getInt("int_param_1"))
        entity.variantNumber_=(rs.getInt("int_param_2"))
        entity.bundleNumber_=(rs.getInt("int_param_3"))
        promoIdArticleData.+=(entity)

      }
    } catch {
      case sqlE: SQLException => {
        log.error("findAdditionalOrderArticleData is failed:")
        throw sqlE
      }
      case e: Throwable => {
        log.error("findAdditionalOrderArticleData is failed:")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
  }

  /**Check MDPlus Environment */
  def isMdPlus(con: Connection): Boolean = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var mdPlus = false
    try {
      log.debug("Read parameter to check if running on  MD/Plus Environment")
      pstmt = con.prepareStatement("select c02k01.C02P01_GET_PAR_C('GLOBAL','MD_PLUS','NO') MD_PLUS from dual ")
      rs = pstmt.executeQuery()
      var ret = ""
      if (rs.next()) ret = rs.getString("MD_PLUS")
      if (ret != null && ret.equalsIgnoreCase("NO")) {
        mdPlus = false
      } else {
        mdPlus = true
      } //end of try
    } catch {
      case sqlE: SQLException => {
        log.error("GetTempTableSequence is failed")
        throw sqlE
      }
      case e: Throwable => {
        log.error("GetTempTableSequence is failed")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    }
    mdPlus
  }

  /**Get The Article Entity Data from List*/

  /*def getArticleEANData(articleEANData: ListBuffer[SCHelperEnity], ordArtele: OrderArticleEntity): JBigInteger = {
    val aen = articleEANData.filter(_.avg == ordArtele.avg).headOption
    aen.isDefined match {
      case true => ordArtele.buyingEAN_=(aen.get.buyingEAN)
      case false => Nothing do
    }
    ordArtele.buyingEAN
  }*/
  
  def getArticleEANData(articleEANData: ListBuffer[SCHelperEnity], ordArtele: OrderArticleEntity): JBigInteger = {
    articleEANData.filter(_.avg == ordArtele.avg).headOption match {
      case Some(x) => {
        var buyingEAN = x.buyingEAN.toString()
        RootApp.eaninfo.split(",").filter(ele => buyingEAN.startsWith(ele)).size > 0 match {
          case true  => ordArtele.buyingEAN = null
          case false => ordArtele.buyingEAN_=(x.buyingEAN)
        }

      }
      case None => // Nothing to do if No EAN is found
    }
    ordArtele.buyingEAN

  }

  /**Get The Supplier Article no*/

  def getSuplrPosandArtNo(articleSupplierData: ListBuffer[SCHelperEnity], ordArtele: OrderArticleEntity): OrderArticleEntity = {
    val asd = articleSupplierData.filter(_.avg == ordArtele.avg).headOption
    asd.isDefined match {
      case true => {
        ordArtele.supplierPosition_=(asd.get.supplierPosition)
        ordArtele.supplierArticleNumber_=(asd.get.supplierArticleNumber)
      }
      case false => /*Nothing do*/
    }
    ordArtele
  }

  /**Get The Subsystem of Article Data from ListBuffer*/

  def getSubsysArticleData(subsysArticleData: ListBuffer[SCHelperEnity], ordArtele: OrderArticleEntity): JBigInteger = {
    val sad = subsysArticleData.filter(_.avg == ordArtele.avg).headOption
    sad.isDefined match {
      case true => ordArtele.subsysArticleNumber_=(sad.get.subsysArticleNumber)
      case false => /*Nothing do*/
    }
    ordArtele.subsysArticleNumber
  }

  /**Get Promotion Article Data from ListBuffer*/

  def getPromotionArticleData(promoIdArticleData: ListBuffer[SCHelperEnity], ordArtele: OrderArticleEntity): JBigInteger = {
    val pad = promoIdArticleData.filter(_.avg == ordArtele.avg).headOption
    pad.isDefined match {
      case true => ordArtele.promotionID_=(pad.get.promotionID)
      case false => /*Nothing do*/
    }
    ordArtele.promotionID
  }
  
def findNBPOnOrdersForSuppliers(suppliers: ListBuffer[JBigInteger], hierarchyNumber: JBigInteger, orderDate: Date, con: Connection): HashMap[Int, Int] = {
    val returnMap = HashMap[Int, Int]()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null

    try {
      if (orderDate != null && hierarchyNumber != null) {

        pStmt = con.prepareStatement(dbLinkQuery)
        log.debug("findNBPOnOrdersForSuppliers" + dbLinkQuery)
        pStmt.setString(1, hierarchyNumber.toString())
        pStmt.setDate(2, DateUtil.toSqlDate(orderDate))

        var dbLink: String = null
        rs = pStmt.executeQuery()
        while (rs.next()) {
          dbLink = rs.getString("dbLink")
        } //end of while

        val queryString = new StringBuffer()
        queryString.append(supplrQuery1)

        if (dbLink != null && "".compareTo(dbLink) != 0)
          queryString.append("" + dbLink)
        queryString.append(supplrQuery2)

        if (suppliers != null) {
          if (!suppliers.isEmpty) {
            for (supplierNumber <- suppliers) {
              queryString.append(supplierNumber)
              queryString.append(",")
            }
            queryString.deleteCharAt(queryString.length() - 1)
          } else {
            queryString.append("0000")
          }
          queryString.append("))")
        }

        pStmt = con.prepareStatement(queryString.toString())
        log.debug("findNBPOnOrdersForSuppliers" + queryString)
        pStmt.setDate(1, DateUtil.toSqlDate(orderDate))
        pStmt.setString(2, hierarchyNumber.toString())

        rs = pStmt.executeQuery()
        val queryList = ListBuffer[String]()
        while (rs.next()) {
          val supplier = rs.getInt("lief_nr")
          val nbpOnOrder = if(rs.getString("druck_reke") != null) rs.getInt("druck_reke") else 0
          if(rs.getString("lief_nr") != null){returnMap.put(supplier, nbpOnOrder)}
        }

      }
    } catch {
      case e: Exception => {
        if (suppliers != null) {
          if (!suppliers.isEmpty) {
            for (supplierNumber <- suppliers) {
              returnMap.put(supplierNumber.toInt, 1)
            }
          }
        }
        log.error("findNBPOnOrdersForSuppliers" ,e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    returnMap
  }
  /*def findNBPOnOrdersForSuppliers(suppliers: ListBuffer[JBigInteger], hierarchyNumber: JBigInteger, orderDate: Date, con: Connection): HashMap[JBigInteger, Boolean] = {
    val returnMap = HashMap[JBigInteger, Boolean]()
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null

    try {
      if (orderDate != null && hierarchyNumber != null) {

        pStmt = con.prepareStatement(dbLinkQuery)
        log.debug("findNBPOnOrdersForSuppliers" + dbLinkQuery)
        pStmt.setString(1, hierarchyNumber.toString())
        pStmt.setDate(2, DateUtil.toSqlDate(orderDate))

        var dbLink: String = null
        rs = pStmt.executeQuery()
        while (rs.next()) {
          dbLink = rs.getString("dbLink")
        } //end of while

        val queryString = new StringBuffer()
        queryString.append(supplrQuery1)

        if (dbLink != null && "".compareTo(dbLink) != 0)
          queryString.append("" + dbLink)
        queryString.append(supplrQuery2)

        if (suppliers != null) {
          if (!suppliers.isEmpty) {
            for (supplierNumber <- suppliers) {
              queryString.append(supplierNumber)
              queryString.append(",")
            }
            queryString.deleteCharAt(queryString.length() - 1)
          } else {
            queryString.append("0000")
          }
          queryString.append("))")
        }

        pStmt = con.prepareStatement(queryString.toString())
        log.debug("findNBPOnOrdersForSuppliers" + queryString)
        pStmt.setDate(1, DateUtil.toSqlDate(orderDate))
        pStmt.setString(2, hierarchyNumber.toString())

        rs = pStmt.executeQuery()
        val queryList = ListBuffer[String]()
        while (rs.next()) {
          val supplier = new JBigInteger(rs.getString("lief_nr"))
          val nbpOnOrder: String = rs.getString("druck_reke")
          if (nbpOnOrder != null && supplier != null) {
            if (nbpOnOrder != null && nbpOnOrder.toInt == 1)
              returnMap.put(supplier, true)
            else if (nbpOnOrder != null && nbpOnOrder.toInt == 0)
              returnMap.put(supplier, false)
            else
              returnMap.put(supplier, false)
          }
        }

      }
    } catch {
      case e: Exception => {
        if (suppliers != null) {
          if (!suppliers.isEmpty) {
            for (supplierNumber <- suppliers) {
              returnMap.put(supplierNumber, true)
            }
          }
        }
        log.error("findNBPOnOrdersForSuppliers" ,e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    returnMap
  }*/

  /**
   * set supplier  MOQ and FACTOR for each  article
   */
  def findMOQMultipleForArticleSuppliers(artNr: Int, varNr: Int, gebiNr: Int, supNo: Int, con: Connection): (BigDecimal, Boolean) = {
    val pStmt = con.prepareStatement(artSuppMOQFactorQuery)
    var rs: ResultSet = null
    var moq = new BigDecimal(1); var suppFactor = false
    try {
      log.debug("artSuppMOQFactorQuery:" + artSuppMOQFactorQuery)
      /** set the input values */
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, varNr)
      pStmt.setInt(3, gebiNr)
      pStmt.setInt(4, supNo)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        moq = if (rs.getBigDecimal("moq") != null && rs.getBigDecimal("moq") != 0) rs.getBigDecimal("moq") else moq
        suppFactor = if (rs.getInt("isMultiple") == 0) false else true
      } //end of while	

    } catch {
      case sqlE: SQLException => {
        log.error("setSuppMOQAndFactor()  failed:")
        throw sqlE
      }
      case e: Exception => {
        log.error("setSuppMOQAndFactor()  failed:")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    (moq, suppFactor)
  } // end of setSuppMOQAndFactor

  /**  Messages Write in The Table*/

  def writeInMesgTable(messageType: String, message: String, priority: String, sqlError: String, con: Connection) = {
    var stmt: CallableStatement = null
    try {
      stmt = con.prepareCall("{call ZB010K01.log_msg(?,?,?,?)}")
      log.debug("Write InMesg Table" + message)
      stmt.setString(1, messageType);
      stmt.setString(2, message);
      stmt.setString(3, priority);
      stmt.setString(4, sqlError);
      stmt.execute();
    } catch {
      case sqlE: SQLException => {
        log.error("writeInMesgTable() operation isfailed"); throw sqlE
      }
      case e: Exception => {
        log.error("writeInMesgTable() operation has failed of SCGlue" , e)
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
    }
  }

  /** Calculated The Selected Data*/

  def calculateSelectionDate(orderDate: Date, deliveryDate: Date, checkOnlyDeliveryDateStore: Boolean, supplierNumber: JBigInteger, orderType: String, con: Connection): Date = {
    var selectionDate: Date = null
    val orGlue = new OrderReportsTabGlue()
    val actualParamConfig = orGlue.loadOrderReportsParam()
    val bewBubp = getSupplierBewBubp(supplierNumber, deliveryDate, con)
    if (bewBubp == 0) {
      /**Need to check the legacy and work out here*/
    } else {
      if (bewBubp.intValue() == 2) selectionDate = orderDate
      else if (bewBubp.intValue() == 1) {
        if (orderType == RootAppConstants.BBXD_TYP || orderType == RootAppConstants.RUSH_TYP) {
          selectionDate = SCCommonUtil.calLeadtimeCorrDelDate(actualParamConfig.considerSundayForLeadtimeCorrection, actualParamConfig.correctionLeadtimeBBXDOrder, deliveryDate);
          if (selectionDate.before(orderDate))
            selectionDate = orderDate
        } else {
          selectionDate = deliveryDate
        }
      } else selectionDate = orderDate
    }
    selectionDate
  }

  /**Get The Supplier Bubp price */
  def getSupplierBewBubp(supplierNumber: JBigInteger, selectionDate: Date, con: Connection): Double = {
    var pstmt: PreparedStatement = null
    var bewBubp: Double = 0
    try {
      if (supplierNumber != null) {
        pstmt = con.prepareStatement(bewBubpQry)
        log.debug("GetSupplierBewBubp" + bewBubpQry)
        pstmt.setBigDecimal(1, new JBigDecimal(supplierNumber))
        pstmt.setDate(2, DateUtil.toSqlDate(selectionDate))
        val rs = pstmt.executeQuery()
        while (rs.next()) bewBubp = rs.getDouble("bew_bubp")
        if (bewBubp == 0 || bewBubp == 0) bewBubp = this.getDefaultValueForBewBubp(con)
      } else bewBubp = this.getDefaultValueForBewBubp(con);
      bewBubp
    } catch {
      case sqlE: SQLException => {
        log.error("GetTempTableSequence is failed:")
        throw sqlE
      }
      case e: Throwable => {
        log.error("GetTempTableSequence is failed:")
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
    } //end of try

  }

  /**Get DefaultValue For BewBubp*/
  def getDefaultValueForBewBubp(con: Connection): Double = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var text: Double = 0
    try {
      if (con != null) {
        pStmt = con.prepareStatement(defaultBewBubpQry)
        log.debug("GetDefaultValueForBewBubp" + defaultBewBubpQry)
        rs = pStmt.executeQuery()
        if (rs.next()) text = rs.getDouble("text")
      }
    } catch {
      case sqlE: SQLException => {
        log.error("GetTempTableSequence is failed:")
        throw sqlE
      }
      case e: Throwable => {
        log.error("GetTempTableSequence is failed:")
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of try
    text
  }
  /**getting article price from master tables*/
  def getArtBuyingPrice(artNr: Int, varNr: Int, gebiNr: Int, suppNr:Integer, dcNr: Int, orderDate: Date, deliveryDate: Date, con: Connection,menge:Int=0) = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var actualBuyingPrice = BigDecimal.ZERO
    var deldate:Date=new Date
    val selectionDate = calculateSelectionDate(orderDate, deliveryDate, true,JBigInteger.valueOf(suppNr.toLong), filterEnty.ordType, con)
    try {
      if(RootApp.considerMRP){
        val dcHierlfd = getDcHierlfd(dcNr, con)
        val vkGebiNr = new MRPUtils().getVkGebiNr(artNr, varNr, gebiNr, deliveryDate, con)
        log.debug("bubp4MRPArticlesQuery :" + bubp4MRPArticlesQuery)
        pStmt = con.prepareStatement(bubp4MRPArticlesQuery)
        pStmt.setInt(1, artNr)
        pStmt.setInt(2, varNr)
        pStmt.setInt(3, vkGebiNr)
        pStmt.setInt(4, suppNr)
        pStmt.setInt(5, dcHierlfd)
        pStmt.setDate(6, DateUtil.toSqlDate(selectionDate))
        rs = pStmt.executeQuery()
      while (rs.next()) {
        actualBuyingPrice = rs.getBigDecimal("bubp")
      }
      }
      else{
      pStmt = con.prepareStatement(artBuyPriceQry2)
      pStmt.setInt(1, artNr)
      pStmt.setInt(2, varNr)
      pStmt.setDate(3, DateUtil.toSqlDate(selectionDate))
      pStmt.setInt(4, suppNr)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        actualBuyingPrice = rs.getBigDecimal("stgrp_eur")
      }
    }
      if(deliveryDate!=null)
        deldate=deliveryDate
      else
        deldate=DateUtil.getNextDayDate(new Date)
      if(priceType.equalsIgnoreCase("BUBP")) actualBuyingPrice
      else actualBuyingPrice=new BigDecimal (getNBPnNNBP(artNr, varNr, gebiNr,orderDate ,suppNr.intValue() , dcNr, actualBuyingPrice.floatValue(), RootApp.vl_HierLfd, menge, "Log",deldate))
    }catch{
      case e: Exception => log.error("getArtBuyingPrice operation failed",e)
    }
    actualBuyingPrice
  }
  
  /**Check for the given supplier and Print the comment in English or in local language*/
  def checkIsFoerignSupplier(suppNo:Long) = {
    var pStmt: PreparedStatement = null
    var rs: ResultSet = null
    var suppLang: String = null
    var exceptionLangList = List("")
    var isForeignSupplier = false
    val con = RootApp.datasource.getConnection()
    val exceptionlist=RootApp.exceptionLang
    try {
      pStmt = con.prepareStatement(forigenSuppCheckQry)
      log.debug("checkIsFoerignSupplier" + forigenSuppCheckQry)
      pStmt.setLong(1,suppNo)
      rs = pStmt.executeQuery()
      if (rs.next()) suppLang = rs.getString("lang")
        exceptionLangList = exceptionlist.split(",").toList 
      if (suppLang != null) {
        if (exceptionLangList.contains(suppLang.toUpperCase())) isForeignSupplier = false
        else isForeignSupplier = true
      } else isForeignSupplier = true

    } catch {
      case sqlE: SQLException => {
        log.error("checkIsFoerignSupplier is failed:", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("checkIsFoerignSupplier is failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close
    } //end of finally
    isForeignSupplier
  }

  
  /**Based on order type , get the article information*/
  def getDateBasedOnType(ordDate:Date,delDate:Date): Date = {
    filterEnty.ordType match {
      case RootAppConstants.DSD_TYP | RootAppConstants.STOC_TYP | RootAppConstants.PRE_TYP_UPDT | RootAppConstants.RUSH_TYP | RootAppConstants.RUSH_TYP_UPDT => delDate
      case _ => ordDate
    }
  }
  
    /*To get DChierlfd */
   
  def getDcHierlfd(dcNr: Int, con: Connection): Int = {
    var dcHierlfd = 0
    var prst: PreparedStatement = null
    try {
      prst = con.prepareStatement(dcHierLfdQury)
      prst.setInt(1, dcNr)
      val rs = prst.executeQuery()
      if (rs.next) {
        dcHierlfd = rs.getInt("hier_lfd_dc")
      }
    } catch {
      case e: Exception       => log.debug("getDcHierlfd failed: ", e)
      case sqle: SQLException => log.debug("getDchierlfd failed: ", sqle)
    } finally {
      if (prst != null) prst.close()
    }
    dcHierlfd
  }// end of getDcHierlfd
  
   def getPriceType(puar:Int):String={
    var priceType:String=RootAppConstants.BUBP   
    var con:Connection=null
    var prst: PreparedStatement = null
     var rs: ResultSet = null
    try {
       con = RootApp.datasource.getConnection()
      prst = con.prepareStatement(bubpnbupQuery)
      prst.setInt(1, puar)
      rs = prst.executeQuery()
      if (rs.next) {
        priceType = rs.getString("price_type")
        
      }
    } catch {
      case e: Exception       => log.debug("getPriceType failed: ", e)
      case sqle: SQLException => log.debug("getPriceType failed: ", sqle)
    } finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (con != null) con.close
    }
    priceType
  }
    def getHierlfd( stNo:Int): Int = {
    var dcHierlfd = 0
    var con:Connection=null
    var prst: PreparedStatement = null
    try {
       con = RootApp.datasource.getConnection()
      prst = con.prepareStatement(slQuery)
     
      prst.setInt(1,stNo)
      val rs = prst.executeQuery()
      if (rs.next) {
        dcHierlfd = rs.getInt("hier_lfd")
      }
    } catch {
      case e: Exception       => log.debug("getSalesLineHierlfd failed: ", e)
      case sqle: SQLException => log.debug("getSalesLineHierlfd failed: ", sqle)
    } finally {
      if (prst != null) prst.close()
      if(con!=null)con.close
    }
    dcHierlfd
  } // end of getDcHierlfd

  def getNBPnNNBP(artNr: Int, variant: Int, gebi: Int, bestell_Date: Date, lief_nr: Int, log_Lief_nr: Int, bubpVale: Float, hierLfd_vl: Int, menge: Int, logs: String,deliveryDate:Date):Float={
    var con: Connection = null
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    var stmt: CallableStatement = null
    var nbp = 0.0f
    var nnbp = 0.0f
    var result = 0.0f
    try {
      
         con = RootApp.datasource.getConnection()
      stmt = con.prepareCall("{call zb150k01.set_bubp_nnek_reke4storemmsdc(?,?,?,?,?,?,?,?,?,?,?,?,?)}")
      
      stmt.setInt(1, artNr);
      stmt.setInt(2, variant);
      stmt.setInt(3, gebi);
      stmt.setDate(4, DateUtil.toSqlDate(bestell_Date))
      stmt.setInt(5, lief_nr);
      stmt.setInt(6, log_Lief_nr);
      stmt.setFloat(7, bubpVale);
      stmt.setInt(8, hierLfd_vl);
      stmt.setInt(9, menge);
      stmt.setString(10, logs);
      stmt.registerOutParameter(11, java.sql.Types.FLOAT);
      stmt.registerOutParameter(12,  java.sql.Types.FLOAT);
      stmt.setDate(13, DateUtil.toSqlDate(deliveryDate))
      stmt.execute();

      nbp = stmt.getFloat(11)
      nnbp = stmt.getFloat(12)
      if (priceType == RootAppConstants.NBP) result = nbp else result = nnbp

    } catch {

      case sqlE: SQLException => {
        log.error("getNBPnNNBP() operation isfailed"); throw sqlE
      }
      case e: Exception => {
        log.error("getNBPnNNBP() operation has failed of SCGlue" , e)
        throw e
      }

    } finally {
      if (stmt != null) stmt.close()
      if(con!=null)con.close()
    }
    result
  }

  def getBUBP(dcNum: Int, ordDay: Date, delDay: Date, art: Int, varint: Int, supNo: Int): Float = {
    var stmt: CallableStatement = null
    val con = RootApp.datasource.getConnection()
    
    /** Get the In Memory Article Information */
    try {
      log.debug("Start exportPredOrders ...")

      stmt = con.prepareCall("{? = call zb150k01.get_bubp4stk_exp(?,?,?,?,?,?)}")
      log.debug(" calLeadtimeCorrDelDateForDC: function call zb150k01.get_bubp4stk_exp(?,?,?,?,?,?) ")
      //set out parameters
      stmt.registerOutParameter(1, java.sql.Types.FLOAT)
      //set Input parameters  
      stmt.setDate(2, DateUtil.toSqlDate(ordDay))
      stmt.setDate(3, DateUtil.toSqlDate(delDay))
      stmt.setInt(4, art)
      stmt.setInt(5, varint)
      stmt.setInt(6, supNo)
      stmt.setInt(7, dcNum)
      // Execute the procedure call 
      stmt.execute()
      val msg = stmt.getFloat(1)
      msg
    } catch {
      case sqlE: SQLException => {
        throw sqlE
      }
      case e: Exception => {
        throw e
      }
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
    } //end of finally
  } //end of calLeadtimeCorrDelDateForDC
   
  
  val dcHierLfdQury = "select hier_lfd_dc from LI_HIER_KOND_PFL_REST_DAT  where lief_nr=?"

  val paxdSupplr = """ select ps.lief_nr as supplr from zb_t_paxd_lieferanten_xd ps """

  /** Query to get the TEMP_PARAMETER_ID of ZB_T_TEMP_PARAMETER table*/

  val tempParamIDQuery = """select HBU_SEQ01.nextVal as req_seq from dual"""

  val paramIDQuery = """SELECT HBV_SEQ01.NEXTVAL as req_seq FROM dual"""

  val emptryOrdQuery = """SELECT DISTINCT leer.art_nr as leerartnr,
    									leer.var as leervar, 
    									leer.gebi_nr as leergebinr, 
    									orig.art_nr as origartnr,
    									orig.ek_gebi_nr as origgebinr, 
    									orig.menge_per_leerg_einh as origmenge 
    	  					       FROM ma_var_gebi leer, ma_hier_ek_gebi_dat orig, zb_t_temp_parameter param 
    	 							WHERE leer.art_nr IN (SELECT a.art_nr_leerg as leerartnr2 
    	  											FROM ma_hier_ek_gebi_dat a, rt_hier_snap b, zb_t_temp_parameter param 
    	  											WHERE a.art_nr = param.int_param_1 
    	  											AND a.ek_gebi_nr = param.int_param_3 
    	  											AND TRUNC(sysdate) BETWEEN a.gueltig_ab AND a.gueltig_bis 
    	  											AND TRUNC(sysdate) BETWEEN b.gueltig_ab AND b.gueltig_bis 
    	  											AND a.hier_lfd = b.hier_lfd 
    	  											AND b.hier_lfd IN (SELECT hier_lfd 
    	  															FROM rt_hier_snap 
    	  															CONNECT BY PRIOR hier_zuordnung = hier_lfd)
    	  															AND param.parameter_id = ?)
    	  															AND orig.art_nr = param.int_param_1 
    	  															AND orig.ek_gebi_nr = param.int_param_3 
    	  															AND orig.art_nr_leerg = leer.art_nr 
    	  															AND TRUNC(sysdate) BETWEEN orig.gueltig_ab AND orig.gueltig_bis"""

  val dbLinkQuery = """ SELECT zb010k01.get_dblink_md(( SELECT vl.vl 
   												 from rt_vl2 vl 
 												 WHERE vl.hier_lfd = ? 
					 							 AND TRUNC(?) BETWEEN vl.gueltig_ab AND vl.gueltig_bis) 
											   ) as dbLink FROM dual """

  val supplrQuery1 = """ SELECT DISTINCT lief_nr, 
   							 NVL(druck_reke_vl, 
   							 druck_reke_vl0) druck_reke    
 								FROM (SELECT best.lief_nr, best.hier_lfd, NVL(best.druck_reke, 0) druck_reke_vl0,    
		    	   						LEAD (NVL(best.druck_reke, 0), 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) druck_reke_vl,
		    	   						LAG (best.hier_lfd, 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) previous_vl,
		    	   						LEAD (best.hier_lfd, 1) OVER (PARTITION BY best.lief_nr ORDER BY best.hier_lfd) next_vl   
		       	   				FROM li_bestell """
  val supplrQuery2 = """ best WHERE  
		    	  			TRUNC(?) BETWEEN best.gueltig_ab AND best.gueltig_bis  
		    	  			AND best.lts_nr = 1  
		    	  			AND best.hier_lfd IN (0, ?)
		    	  			AND best.lief_nr IN ( 
   				  """

  val artMainData = """  SELECT DISTINCT art.art_nr,
   									art.var, 
   									art.gebi_nr,
   									art.art_bez,
   									art.var_bez,
   									art.gebi,
   									gebi.uc4_verp_art 
    	    			   FROM zb_artikel_view art, 
   								ma_gebi_log_dat gebi,
   								zb_t_temp_parameter param 
    	    			   WHERE art.art_nr = param.int_param_1 
    	    				    AND art.var = param.int_param_2 
 								AND art.gebi_nr = param.int_param_3 
 								AND gebi.art_nr = art.art_nr 
    	    					AND gebi.gebi_nr = art.gebi_nr 
    	    					AND TRUNC(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis 
    	    					AND TRUNC(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis 
 								AND TRUNC(?) BETWEEN gebi.gueltig_ab AND gebi.gueltig_bis 
 								AND param.parameter_id = ? 
   				"""
  val artMLDesc = """  SELECT art.art_nr,
   							art.art_bez,
   							var.var,
   							var.sorten_text,
   							var.groessen_text,
   							adr.komm_sprache supplier_lang,
   							art.sprach_kz  desc_lang,  
                			adr.plkz supplier_country
		    		   FROM bd_adressen adr,
   							li_lieferant lief,
   							ma_ww_dat_ml art,
   							ma_var_dat_ml var,
   						--	c15_data_languages c15,
   							zb_t_temp_parameter param   
 					   WHERE adr.adr_sl = lief.w11_adr_sl   
		     				AND ((art.sprach_kz = adr.komm_sprache AND var.sprach_kz = adr.komm_sprache)    
		          							OR (art.sprach_kz = 'ENG' AND var.sprach_kz = 'ENG'))   
		     				AND art.art_nr = var.art_nr   
		     		--		AND c15.basis_sprache = 1   
		     				AND lief.lief_nr = ?   
		     				AND var.art_nr = param.int_param_1   
		     				AND var.var = param.int_param_2   
 						--	AND NVL(adr.komm_sprache,c15.sprach_kz) <> c15.sprach_kz  
  							AND adr.plkz !=  ?
		     				AND TRUNC(sysdate) BETWEEN adr.gueltig_ab AND adr.gueltig_bis   
		     				AND TRUNC(sysdate) BETWEEN art.gueltig_ab AND art.gueltig_bis  
		     				AND TRUNC(sysdate) BETWEEN var.gueltig_ab AND var.gueltig_bis 
		     				AND param.parameter_id = ? 
   				"""

  val defaultBewBubpQry = """ select text    
		     						from li_text 
		    						where module  = 'LM501F11'    
		      						and arg1    = 'DEFAULT_BUBP'    
		      						and lang_id = 'GER' """

  val artBuyPriceQry = """  SELECT  mvld.art_nr, 
    							  mvld.var, 
    							  mvld.stgrp_eur  
	    	  					  FROM 	ma_var_lief_dat mvld, 
    									zb_t_temp_parameter param  
	    	  					  WHERE mvld.art_nr = param.int_param_1  
	    	  					  AND mvld.var = param.int_param_2  
	    	  					  AND TRUNC(?) BETWEEN mvld.gueltig_ab AND mvld.gueltig_bis  
	    	  					  AND param.parameter_id = ?  
	    	  					  AND mvld.lief_nr = ?  
    				"""
  val artvarEanQry = """   SELECT mebd.art_nr, 
    							 mebd.var, 
    							 mebd.gebi_nr, 
    							 mebd.ean 
    	     					 FROM ma_ean_best_dat mebd, 
    								  zb_t_temp_parameter param 
    	     					WHERE mebd.art_nr = param.int_param_1 
    	     					AND mebd.var = param.int_param_2 
    	     					AND mebd.gebi_nr = param.int_param_3 
    	     					AND TRUNC(sysdate) BETWEEN mebd.gueltig_ab AND mebd.gueltig_bis 
    	     					AND param.parameter_id = ? 
    	     					AND mebd.lief_nr = ? 
    				"""
  val artSuplrParamQry = """ 	SELECT  mvegld.art_nr,
    								mvegld.var , 
    								mvegld.gebi_nr, 
    								mvegld.lief_pos_nr, 
    								mvegld.art_nr_lief
    	   							FROM ma_var_ek_gebi_lief_dat mvegld, 
    									 zb_t_temp_parameter param
    	   							WHERE mvegld.art_nr = param.int_param_1
    	   							AND mvegld.var = param.int_param_2
    	   							AND mvegld.gebi_nr = param.int_param_3
    	   							AND TRUNC(sysdate) BETWEEN mvegld.gueltig_ab AND mvegld.gueltig_bis 
    	   							AND param.parameter_id = ? 
    	   							AND mvegld.lief_nr = ?   
    				"""
  val subsysArtQry1 = """ 	SELECT   ZB150K01.getSubsysNr(param.int_param_1, param.int_param_2, param.int_param_3, trunc(?), ?) subsys_art_nr, 
    								param.int_param_1, 
    								param.int_param_2,
    								param.int_param_3
    	   							FROM     			 
    									zb_t_temp_parameter param 
    	  							WHERE param.parameter_id = ?
                      
    				"""
  val promoArtQry = """ 			SELECT zb020k01.get_promo_id_sl(?, param.int_param_1, param.int_param_2, param.int_param_3, ?) as promo_id_sl,
    									   param.int_param_1, 
    									   param.int_param_2, 
    									   param.int_param_3
    	  									FROM zb_t_temp_parameter param 
    	  									WHERE param.parameter_id = ?
    				"""

  /**
   * Query tO get MOQ and FACTOR for the  article and Supplier
   */
  val artSuppMOQFactorQuery = """
							  SELECT moq, isMultiple
							  FROM (SELECT   NVL (mhve.miab_menge, 1) AS moq,
							                 NVL (mhve.vielf_kz, 1) AS isMultiple
							            FROM ma_hier_var_ek_gebi_lief_dt mhve
							           WHERE 1 = 1
							             AND TRUNC (SYSDATE) BETWEEN TRUNC (mhve.gueltig_ab)
							                                     AND TRUNC (mhve.gueltig_bis)
							             AND (mhve.hier_lfd = 0 OR mhve.hier_lfd IN (SELECT hier_lfd FROM zb_vl WHERE kz_aktiv = 1))
							             AND art_nr = ?
							             AND var = ?
							             AND gebi_nr = ?
							             AND lief_nr = ?
							        ORDER BY mhve.hier_lfd DESC)
							 WHERE ROWNUM = 1
							"""

  val bewBubpQry = """  SELECT bew_bubp  
			   				FROM li_lts_bewertung_ek_preis  
			  				WHERE lief_nr = ?  
			    			AND trunc( ? ) between gueltig_ab and gueltig_bis  
     			"""
  val insertTempQry=""" INSERT INTO ZB_T_TEMP_PARAMETER (TEMP_PARAMETER_ID, PARAMETER_ID, INT_PARAM_1,INT_PARAM_2,INT_PARAM_3)
    													VALUES (?,?, ?,?,? ) """

  val deleteTempQry=""" delete from ZB_T_TEMP_PARAMETER t where t.PARAMETER_ID = ? """
  val artBuyPriceQry2 = """ SELECT  mvld.art_nr, 
    							  mvld.var, 
    							  mvld.stgrp_eur  
	    	  					  FROM 	ma_var_lief_dat mvld 
	    	  					  WHERE mvld.art_nr = ?
	    	  					  AND mvld.var = ?
	    	  					  AND TRUNC(?) BETWEEN mvld.gueltig_ab AND mvld.gueltig_bis  
	    	  					   AND mvld.lief_nr = ?"""
								   
  val forigenSuppCheckQry = """
    select distinct a.lief_nr supp,b.komm_sprache lang
      from bd_adressen b, li_lieferant a
            where b.adr_sl =a.w11_adr_sl
            and a.lief_nr = ?
            and  trunc(sysdate) between trunc(b.gueltig_ab) and trunc(b.gueltig_bis)
            and rownum =1
    """
  
  val exceptionSuppCheckQry = """
    SELECT c_value FROM C02_PARAMETERS 
      where 1=1 
       and name = 'EXCEPTION_SPRACHE' 
      and structure = 'ZB'
      """

   /**
   * TO get bubp price
   */
  val bubp4MRPArticlesQuery = """
          select art_nr, var, vk_gebi_nr, mrp_aktiv_kz, mrp_id, ek_preis bubp, 0 mrp_kz, null mrp, null vat, null EK_MWST
              from MA_HIER_MRP_MASTER_VIEW
              where 1=1
                  and art_nr = ?
                  and var = ?
                  and vk_gebi_nr = ?
                  and lief_nr = ?
                  and hier_lfd = ?
                  and  trunc(?) between gueltig_ab and gueltig_bis
          """

  val bubpForMRPArticlesQuery ="""
     select mhmmv.art_nr, mhmmv.var, mhmmv.ek_preis 
                  from MA_HIER_MRP_MASTER_VIEW mhmmv,
                  zb_t_temp_parameter param
                  where 1=1
                   AND mhmmv.art_nr = param.int_param_1
                   AND mhmmv.var = param.int_param_2
                   AND mhmmv.vk_gebi_nr = zb300k01.get_vk_gebi_nr( param.int_param_1, param.int_param_2, param.int_param_3, sysdate)
                   AND mhmmv.lief_nr = ?
                   AND mhmmv.hier_lfd = ?
                   AND TRUNC(?) BETWEEN mhmmv.gueltig_ab AND mhmmv.gueltig_bis
                   AND param.parameter_id = ? 
    """
    val bubpnbupQuery=""" select NVL(price_type,'BUBP') as price_type from zb_eksg_xd where eksg=?"""
  
  val slQuery=""" select hier_lfd from rt_bkz2 where  bkz=? and trunc(sysdate) between gueltig_ab and gueltig_bis"""
  
}//end of SCHelperGlue