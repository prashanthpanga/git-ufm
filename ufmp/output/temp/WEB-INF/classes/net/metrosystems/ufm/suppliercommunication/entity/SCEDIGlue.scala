package net.metrosystems.ufm.suppliercommunication.entity

import java.sql.{ PreparedStatement, SQLException, Connection, CallableStatement, ResultSet }
import java.io.{ FileInputStream, BufferedWriter, IOException, OutputStreamWriter }
import java.math.{ BigDecimal => JBigDecimal, RoundingMode, BigInteger => JBigInteger }
import net.metrosystems.ufm.suppliercommunication.email.{ DocumentHolder, EmailConstants, FWMessage, MailUtility, Message }
import net.metrosystems.ufm.generalparameter.entity.{ OrderReportsEntity, OrderReportsTabGlue, SteeringParamEntity }
import net.metrosystems.ufm.suppliercommunication.entity.common.{ CurrencyEntity, SCCommonUtil }
import java.util.{ Date, Locale, Calendar, Properties, Collections }
import java.math.{ BigDecimal, BigInteger }
import com.jcraft.jsch.{ JSchException, ChannelSftp, SftpException }
import scala.collection.mutable.{ HashMap, ListBuffer }
import org.apache.commons.net.ftp.{ FTPClient, FTPReply }
import java.io.{ OutputStream, File, FileOutputStream, ByteArrayInputStream, InputStream, ByteArrayOutputStream }
import javax.crypto.{ CipherInputStream, Cipher }
import com.jcraft.jsch.{ JSch, UserInfo }
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import scala.collection.JavaConversions._
import net.metrosystems.ufm.common.util.UFMUtils
import scala.math.BigInt.javaBigInteger2bigInt
import javax.mail.internet.MimeUtility
import net.metrosystems.base.web.{ RootApp, RootAppConstants }
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.util.UFMUtils
import akka.actor.RootActorPath
import net.metrosystems.ufm.suppliercommunication.entity.common.FormaterUtil
import java.text.SimpleDateFormat
import java.net.SocketException
import org.apache.wicket.Session
import net.metrosystems.base.web.session.RootSession
import sun.misc.BASE64Decoder
import javax.crypto.spec.SecretKeySpec
import java.security.Key
import net.metrosystems.ufm.suppliercommunication.entity.common.SCComparators
import net.metrosystems.ufm.common.util.MRPUtils

@serializable
class SCEDIGlue(filterEnty: SCFilterEntity) extends DBGlue[SCEntity] {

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

  val scHelperGlue = getSCHelperGlue
  def getSCHelperGlue = new SCHelperGlue(filterEnty)
  val vlHierLfd = RootApp.vl_HierLfd
  /**Data Export to EDI form List*/

  def exportToEDI(filterEnty: SCFilterEntity, selectedSuppliers: ListBuffer[SCEntity],
    preOrders: ListBuffer[OrderEntity], dsdOrderArticles: ListBuffer[OrderArticleEntity],orderArticles: ListBuffer[OrderArticleEntity], hostname: String, con: Connection): (ListBuffer[String], ListBuffer[String]) = {
    val errorMessagesList = new ListBuffer[String]()
    val messagesList = new ListBuffer[String]()
   
    try {
      var outMGIFileName: String = null
      var outMGI: BufferedWriter = null
      //var dateStamp = ""
      var deliveryDate: Date = if (filterEnty != null && filterEnty.deliveryDate != null) filterEnty.deliveryDate else null

      val orGlue = new OrderReportsTabGlue()
      var actualParamConfig = orGlue.loadOrderReportsParam()
       val suppEANKzMap = HashMap[Int, String]()
      /**Get HO GLN number*/
      val hoGln = getHoGln(con)
      /**Get the file dir and local time*/
      val result = getFileDirAndTime(hostname, errorMessagesList)
      val fileDir = result._1
      val dateStamp = result._2
        var dsdOrderNumber: BigDecimal = null
        try {
        var exportDataList = loadEDIInfoData(selectedSuppliers, preOrders, dsdOrderArticles,orderArticles, con)
        if (!exportDataList.isEmpty) {
            val dateFormater = new SimpleDateFormat()
            dateFormater.applyPattern("yyyyMMddhhmmss")
            /**In DSD case only use this number*/
            dsdOrderNumber = exportDataList(0).orderNumber
            log.info("Start creating EDI file...")
            try {
              if (!fileDir.equalsIgnoreCase("N")) {
                val mgiFile = new File(fileDir)
                if (!mgiFile.isDirectory()) {
                  mgiFile.mkdirs()
                }
              }
              val country = RootApp.countryBasedOnDB
              var encodingCharset: String = "ISO8859_1" //Standard encoding
              val oMGIFileNameNdCharSet = getOMGIFileNameNdCharSet(fileDir, dateStamp, dsdOrderNumber, country, con)
              outMGIFileName = oMGIFileNameNdCharSet._1; encodingCharset = oMGIFileNameNdCharSet._2;

              outMGI = new BufferedWriter(new OutputStreamWriter(new FileOutputStream(outMGIFileName), encodingCharset))
              log.info("country: " + country + " EDI File charset encoding: " + encodingCharset)
              log.info("EDI File created: " + outMGIFileName)
              messagesList.+=("EDI File created: " + outMGIFileName + " ,creation time: " + dateStamp + " ,charset encoding: " + encodingCharset)
            } catch {
              case e: Exception => {
                log.error("Error creating file for EDI", e)
                throw e
              }
            }

            try {
              var position = 0
              var orderNumber = JBigDecimal.valueOf(0)
              var iln_warenlieferant = ""
              var iln_warenempfaenger = new String()
              var ediKZ: Long = 0
              log.info("Start creating data....")
              /*try {
                exportDataList = scHelperGlue.findEmptiesForOrderArticles(exportDataList, null, con)
                Collections.sort[OrderArticleEntity](exportDataList, SCComparators)
                
              } catch {
                case e: Exception => {
                  errorMessagesList.+=("Error getting empty articles for EDI")
                  throw e
                }
              }*/

              var slHierarchyNr = JBigInteger.valueOf(RootApp.vl_HierLfd)
              var nbpSuppliers = ListBuffer[JBigInteger]()

              if (filterEnty.ordDate == null) filterEnty.ordDate = DateUtil.getCutOffDate()
              exportDataList.foreach(orderArticles => {
                var orderArticle = orderArticles
                var buyingPriceEuro: BigDecimal = null
                var mrp: BigDecimal = null
                var supplierNumber = orderArticle.supplierNumber
                var supplierNumberDC = orderArticle.dcNumber
                //scHelperGlue.findAdditionalOrderArticleData(ListBuffer(orderArticle), JBigInteger.valueOf(supplierNumber.toLong), supplierNumberDC, false, filterEnty.ordDate, slHierarchyNr.toInt, null, deliveryDate, false, null, filterEnty.ordType, con)
              deliveryDate = if (orderArticle.deliveryDate != null)  orderArticle.deliveryDate else filterEnty.deliveryDate 

                if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.RUSH_TYP && slHierarchyNr == 0 && orderArticle.slHierarchyNumber != 0) {
                  slHierarchyNr = orderArticle.slHierarchyNumber
                }
                /**If Buying price is null ,then master table bubp is shown*/
                orderArticle.actualBuyingPrice_=(if (filterEnty.ordType == RootAppConstants.DSD_TYP || (orderArticle.actualBuyingPrice != null && orderArticle.actualBuyingPrice != JBigDecimal.ZERO)) orderArticle.actualBuyingPrice
                else scHelperGlue.getArtBuyingPrice(orderArticle.articleNumber, orderArticle.variantNumber, orderArticle.bundleNumber, orderArticle.supplierNumber, orderArticle.dcNumber,  filterEnty.ordDate, deliveryDate, con,orderArticle.actualQuantity.intValue()))

                if (orderArticle.actualBuyingPrice != null) {
                  nbpSuppliers.+=(JBigInteger.valueOf(supplierNumber.toLong))
                  if (actualParamConfig.priceOnOrders) {
                    try {

                      var nbpOnOrders = scHelperGlue.findNBPOnOrdersForSuppliers(nbpSuppliers, slHierarchyNr, filterEnty.ordDate, con)
                       val druke_reke =  if (nbpOnOrders.get(supplierNumber.toInt) != None) nbpOnOrders.get(supplierNumber.toInt).get else 0
                      if(druke_reke == 0)orderArticle.actualBuyingPrice=null
                       if(druke_reke == 1 || druke_reke == 2) buyingPriceEuro = orderArticle.actualBuyingPrice
                     if(druke_reke == 2 || druke_reke == 3) mrp = orderArticle.MRPPrice

                    } catch {
                      case e: Exception => {
                      log.error("Error getting price on orders information",e)

                      }
                    }

                  }
   
                } else if (orderArticle.emptyArticle) {
                  try {
                   buyingPriceEuro = orderArticle.actualBuyingPrice
                  } catch {
                    case e: Exception => {
                      log.error("Error getting article prices for EDI",e)
                      errorMessagesList.+=("Error getting article prices for EDI")
                      throw e
                    }
                  }
                } else {
                  buyingPriceEuro = JBigDecimal.valueOf(0)
                }

                //new EDI header line, if order number changes....
                if (orderNumber != orderArticle.orderNumber) {
                  orderNumber = orderArticle.orderNumber
                  var headerdata: String = null

                  val EdiKzNdiln_warenlieferant = getEdiKzNdiln_warenlieferant(con, supplierNumber, deliveryDate, errorMessagesList)
                  ediKZ = EdiKzNdiln_warenlieferant._1; iln_warenlieferant = EdiKzNdiln_warenlieferant._2
                  
                  val newDeliverydayDc = getDeliverDayDc(supplierNumberDC,supplierNumber)

                  iln_warenempfaenger = getiln_warenempfaengerNumber(con, if(newDeliverydayDc != 0)newDeliverydayDc else supplierNumberDC,deliveryDate, errorMessagesList)
                   
                  // Get headerdata (for BBXD orders leadtime corrected delivery date, for preorders or dsd original delivery date)
                  //BBXDOrder
                  if (filterEnty.ordType != null && (filterEnty.ordType == RootAppConstants.BBXD_TYP || filterEnty.ordType == RootAppConstants.RUSH_TYP)) {
                    var deliveryDateForSupplier: Date = null
                    try {
                      if (filterEnty.corrDelDateDC != null)
                        deliveryDateForSupplier = filterEnty.corrDelDateDC
                      else {
                             if(filterEnty.parentView.equals(RootAppConstants.SUPPLIER_ASSIGNMENT_VIEW)||(filterEnty.ordType.equals(RootAppConstants.RUSH_TYP))){
                     deliveryDateForSupplier=filterEnty.dcDeldateForDcMap.get(orderArticle.dcNumber).getOrElse(SCCommonUtil.calLeadtimeCorrDelDateForDC(orderArticle.dcNumber,filterEnty.ordDate, orderArticle.deliveryDate))
                       }
                         else{
                           if(filterEnty.ordType.equals(RootAppConstants.RUSH_TYP_UPDT)||filterEnty.ordType.equals(RootAppConstants.BBXD_TYP_UPDT)){
                     deliveryDateForSupplier=filterEnty.dcDeldateForDcMap.get(orderArticle.orderNumber.intValue()).get
                    
                  }
                        
                       // deliveryDateForSupplier = DateUtil.calLeadtimeCorrDelDate(actualParamConfig.considerSundayForLeadtimeCorrection,
                         // actualParamConfig.correctionLeadtimeBBXDOrder, deliveryDate)
                           else{
                           deliveryDateForSupplier = SCCommonUtil.calLeadtimeCorrDelDateForDC(orderArticle.dcNumber,filterEnty.ordDate, orderArticle.deliveryDate)
                         
                           }}
                        if (deliveryDateForSupplier.before(filterEnty.ordDate))
                          deliveryDateForSupplier = filterEnty.ordDate
                      }
                    } catch {
                      case e: Exception => {
                        errorMessagesList.+=("EDI Headerdata: Error getting leadtime corrected delivery date for: " + deliveryDate)
                        deliveryDateForSupplier = deliveryDate
                        throw e
                      }
                    }
                    
                   
                    
                    //for PAXD store ILN has to be used (if not null)
                    if (orderArticle.storeILNNumber != null)
                      headerdata = getExportProducerHeader(iln_warenlieferant, iln_warenempfaenger, orderArticle.storeILNNumber.toString(), supplierNumber, orderNumber,
                        deliveryDateForSupplier, errorMessagesList, orderArticle.paxd, false, true,hoGln,con)

                    else
                      headerdata = getExportProducerHeader(iln_warenlieferant, iln_warenempfaenger, null, supplierNumber, orderNumber,
                        deliveryDateForSupplier, errorMessagesList, orderArticle.paxd, false,true, hoGln,con)

                    //PreOrder or DSDOrder
                  } else if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.STOC_TYP && preOrders != null && !preOrders.isEmpty) {
                    headerdata = getExportProducerHeader(iln_warenlieferant, iln_warenempfaenger, null, supplierNumber, orderNumber,
                      deliveryDate, errorMessagesList, false, false,false, hoGln,con)

                  } else if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.DSD_TYP && dsdOrderArticles != null && !dsdOrderArticles.isEmpty) {
                    if (orderArticle.storeILNNumber != null)
                      headerdata = getExportProducerHeader(iln_warenlieferant, iln_warenempfaenger, orderArticle.storeILNNumber.toString(), supplierNumber, orderNumber,
                        deliveryDate, errorMessagesList, false, true,false, hoGln,con)

                    else
                      headerdata = getExportProducerHeader(iln_warenlieferant, iln_warenempfaenger, null, supplierNumber, orderNumber,
                        deliveryDate, errorMessagesList, false, true,false, hoGln,con)

                  }
                  position = 1

                  // Verify if edi export is allowed  for this producer
                 // if (ediKZ == 1) {
                    outMGI.write(headerdata)
                    outMGI.newLine()
                    log.info("Creating headerdata for new ordernumber...." + orderNumber)
                 // }
                }
                var linedata: String = null
                var storeILN_Warenempfaenger: String = null

                try {
                 val eanKZ =  suppEANKzMap.contains(orderArticle.supplierNumber) match{
                   case true => suppEANKzMap.get(orderArticle.supplierNumber).get
                   case _ => {val eanKz = getEdiEANKZ(orderArticle.supplierNumber,con);suppEANKzMap.+=(orderArticle.supplierNumber.toInt-> eanKz );eanKz}
                 }
                  
                  if (dsdOrderArticles != null && !dsdOrderArticles.isEmpty) {
                    if (orderArticle.storeILNNumber == null)
                      storeILN_Warenempfaenger = "0"
                    else
                      storeILN_Warenempfaenger = orderArticle.storeILNNumber.toString()

                    linedata = getExportProducerLine(orderArticle, storeILN_Warenempfaenger, String.valueOf(position), orderNumber,
                      deliveryDate, buyingPriceEuro, slHierarchyNr,mrp, con,eanKZ)
                  } else {
                    linedata = getExportProducerLine(orderArticle, iln_warenempfaenger, String.valueOf(position), orderNumber,
                      deliveryDate, buyingPriceEuro, slHierarchyNr,mrp, con,eanKZ)
                  }
                  if (linedata != null) {
                    log.debug(linedata)

                  //  if (ediKZ == 1) {
                      outMGI.write(linedata)
                      outMGI.newLine()
                      log.debug("Creating linedata for current order....")
                   // }
                    linedata = null
                    position += 1
                  }
                } catch {
                  case e: Exception => {
                    if (outMGI != null) {
                      outMGI.flush()
                      outMGI.close()
                    }
                    log.error("Error writing file linedata for export", e)
                    throw e
                  }
                }
              })
              if (outMGI != null) {
                outMGI.flush()
                outMGI.close()
                log.info("File closed....")
              }
            } catch {
              case e: Exception => {
                if (outMGI != null) {
                  outMGI.flush()
                  outMGI.close()
                }
                log.error("Error writing file for export",e)
                throw e
              }
            }
            var mgiFile: File = null
            var okFile: File = null

            //Transfer Files
            if (outMGIFileName != null) {
              try {
                log.info("Start transfer created file....")
                var mgiDir = ""

                if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.BBXD_TYP && filterEnty != null)
                  mgiDir = fileDir + "ufmxd_" + filterEnty.userID + "_BBXD_" + filterEnty.projectID.toString() + "_" + dateStamp + ".data";
                else if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.RUSH_TYP)
                  mgiDir = fileDir + "ufmxd_" + filterEnty.userID + "_RUSH_" + dateStamp + ".data"
                else if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.STOC_TYP)
                  mgiDir = fileDir + "ufmxd_" + filterEnty.userID + "_STOCK_" + dateStamp + ".data"
                else if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.DSD_TYP)
                  mgiDir = fileDir + "ufmxd_" + filterEnty.userID + "_DSD_" + dsdOrderNumber + "_" + dateStamp + ".data";
                else
                  mgiDir = fileDir + "ufmxd_" + filterEnty.userID + "_" + dateStamp + ".data"

                mgiFile = new File(mgiDir)

                // If the file contains nothing, it should be deleted.
                if (mgiFile.exists() && mgiFile.length() == 0) mgiFile.delete()
                else {
                  val directory = if (RootApp.ftpSerEdiDir != null || !RootApp.ftpSerEdiDir.equals("N")) RootApp.ftpSerEdiDir.toString() else ""
                  val rootDirectory = if (RootApp.ftpSerEdiRootDir != null || !RootApp.ftpSerEdiRootDir.equals("N")) RootApp.ftpSerEdiRootDir.toString() else ""

                  // ITG HKa
                  var usesftp = RootApp.ediSendSecure
                  var busesftp = false
                  if (usesftp == null || usesftp.length() == 0 || usesftp.equalsIgnoreCase("N")) {
                    usesftp = "N"
                  } else {
                    busesftp = (!usesftp.equalsIgnoreCase("N"))
                  }

                  val user = if (RootApp.ftpUser != null && !RootApp.ftpUser.equals("N")) RootApp.ftpUser.toString() else ""

                  if (user == null || user.length() == 0) {
                    errorMessagesList.+=("No C02-Parameter FTP_SRV_USER defined!")
                  }
                  okFile = new File(mgiDir + ".ok")
                  try {
                    okFile.createNewFile()
                  } catch {
                  case e: Exception => { log.error("Error createNewFile for export",e) }
                  }

                  val srvUrl = if (RootApp.ftpSerEdiUrl != null && !RootApp.ftpSerEdiUrl.equalsIgnoreCase("N")) RootApp.ftpSerEdiUrl.toString() else ""

                  log.info("Try to transfer-> FILE: " + outMGIFileName +
                    ", DIR:" + directory +
                    ", ROOT-DIR: " + rootDirectory +
                    ", SRV: " + srvUrl +
                    ", OK-FILE: " + okFile)

                  // ITG HKA
                  if (!busesftp) {
                    log.info("Transfer with FTP ")

                    val encPassword = RootApp.ftpPwdEdi.toString

                    if (encPassword == null || encPassword.equalsIgnoreCase("N")) {
                      errorMessagesList.+=("No C02-Parameter " + RootAppConstants.PAR_FTP_PW_EDI + " defined!")
                    }
                    val key = new String("Xa1B4xS4")
                    // need to handle with new java class "ReadWriteDES"
                    val password = decode(encPassword, key)
                    //Transfer with FTP
                    transferFileFTP(outMGIFileName, directory, rootDirectory, srvUrl, user, password)
                  } else {
                    log.info("Transfer with SFTP ")

                    //Transfer with SFTP
                    val port = 22
                    transferFileSFTP(outMGIFileName, directory, rootDirectory, srvUrl, port, con)
                  }
                }
              } catch {
                case e: Exception => {
                  if (mgiFile != null) errorMessagesList.+=("EDI File is: " + mgiFile.getAbsolutePath() + " , creation time is: " + dateStamp)
                  log.error("Error EDI transfer",e)
                  throw e
                }
              }
            }
        } else {
          log.error("No data found for EDI export!")
          errorMessagesList.+=("No data found for EDI export : Parameters :");

          if (filterEnty != null && filterEnty.projectID.!=(0))
            errorMessagesList.+=("ProjectID = " + filterEnty.projectID.toString())
          if (filterEnty != null && filterEnty.puar != 0)
            errorMessagesList.+=("PUAR = " + filterEnty.puar.toString())
          if (filterEnty != null && filterEnty.dcNo != 0)
            errorMessagesList.+=("DC = " + filterEnty.dcNo.toString())
          if (dsdOrderNumber.!=(0))
            errorMessagesList.+=("DSDOrderNumber = " + dsdOrderNumber)

          if (selectedSuppliers != null && !selectedSuppliers.isEmpty) {
            errorMessagesList.+=("orderDate    = " + filterEnty.ordDate.toString())
            errorMessagesList.+=("deliveryDate = " + deliveryDate.toString())

            if (filterEnty != null && filterEnty.cutoffTime != 0)
              errorMessagesList.+=("orderCycle   = " + filterEnty.cutoffTime.toString())

            val suppliers = new ListBuffer[String]
            selectedSuppliers.foreach(supplier => {
              suppliers.+=(supplier.supNo + " ")
            })
            errorMessagesList.+=("Suppliers    = " + suppliers)
          }
          if (preOrders != null && !preOrders.isEmpty) {
            val preOrderString = new StringBuffer()
            preOrders.foreach(ele => preOrderString.append(ele.preOrderNumber.toString() + " "))
            errorMessagesList.+=("PreOrders    = " + preOrderString)
          }
        }
      } catch {
        case e: Exception => {
          log.error("edi_export_error has Failed", e)
          throw e
        }
      } finally {
        if (outMGI != null) {
          try {
            outMGI.close()
          } catch {
            case e: Exception => {
              log.error("edi_export_error has Failed", e)
              throw e

            }
          }
        }
      }
      messagesList.foreach(mesg => { scHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, mesg, "I", null, con) })
      messagesList.+=(RootAppConstants.EDI_EXPORT_DONE)
    } catch {
      case sqlE: SQLException => {
        log.error("exportToEDI() operation isfailed",sqlE)
        errorMessagesList.+=("Export error file transfer for EDI")
      }
      case e: Exception => {
        log.error("exportToEDI() operation is failed",e)
        errorMessagesList.+=("Export error file transfer for EDI")
      }
    } finally {

    }
    (errorMessagesList, messagesList)
  }

  /**Transfer the EDI file thorugh FTP protocal*/
  def transferFileFTP(filename: String, originalDirectory: String, rootDirectory: String, serverAddress: String, user: String, password: String): Unit = {
    try {
      var client: org.apache.commons.net.ftp.FTPClient = new FTPClient()
      client.connect(serverAddress)
      var directory = originalDirectory

      log.debug("FTP Connect established!");

      val reply = client.getReplyCode();
      if (!FTPReply.isPositiveCompletion(reply)) {
        throw new IllegalArgumentException("cant connect: " + reply)
      }
      // Login
      if (!client.login(user, password)) {
        log.debug("FTP login failed: User " + user + "/")
        log.debug(if (password != null) "********" else "PW not given!")
        throw new IllegalArgumentException("login failed")
      }
      client.enterLocalPassiveMode()

      // Read file for transfer to FTPClient
      val srcFile = new File(filename)
      val fis = new FileInputStream(srcFile)

      client.changeWorkingDirectory(rootDirectory);
      // Creates the directory, if more than directory have to be created,
      // you must iterate through all paths.
      if (directory != null && directory.toString.trim.size > 0) {
        log.debug("FTP creating directory: " + directory)
        client.makeDirectory(directory.toString())
        directory = directory + "/"
      }

      val okFileName = directory + srcFile.getName() + ".ok"
      client.deleteFile(directory + srcFile.getName())
      client.deleteFile(okFileName)
      // client.storeFile(srcFile.getName(), fis);

      // Create destination file

      var os: OutputStream = client.storeFileStream(directory + srcFile.getName())

      if (os == null) {
        throw new IllegalStateException(client.getReplyString())
      }
      log.debug("FTP writing file ...")
      // Write to ftp client
      var buf = new Array[Byte](4096)
      var len = fis.read(buf)
      while (len > 0) {
        os.write(buf, 0, len); len = fis.read(buf)
      }
      os.close()
      log.debug("FTP writing file finished!")

      client.completePendingCommand()
      os = client.storeFileStream(okFileName)
      if (os == null) {
        throw new IllegalStateException(client.getReplyString())
      }

      log.debug("FTP writing OK file...")

      os.write('X')
      os.close()

      log.debug("FTP writing OK file finished!")
      client.completePendingCommand()

      // Disconnecting from client
      client.disconnect()

      log.debug("FTP transfer all done!")
    } catch {
      case se: SocketException => {
        log.error("FTP Connection failed due to SocketException FTP_TECHNICAL_ERROR!", se)
        throw se
      }
      case ioe: IOException => {
        log.error("FTP Connection failed due to IOException FTP_TECHNICAL_ERROR!",ioe)
        throw ioe
      }
      case e: Exception => {
        log.error("FTP Connection failed due to Exception FTP_TECHNICAL_ERROR!",e)
        throw e
      }
    }
  }

  def transferFileSFTP(filename: String, originalDirectory: String, rootDirectory: String, serverAddress: String, port: Int, con: Connection): Unit = {

    var directory = originalDirectory
    log.info("directory"+directory)
    var l_step = 0

    val privateKey = if (RootApp.ftpSerSecurePath != null && !RootApp.ftpSerSecurePath.equals("N")) RootApp.ftpSerSecurePath + "/id_rsa" else "/id_rsa"
    val knownHosts = if (RootApp.ftpSerSecurePath != null && !RootApp.ftpSerSecurePath.equals("N")) RootApp.ftpSerSecurePath + "/known_hosts" else "/known_hosts"
    log.info("privateKey"+privateKey)
    log.info("knownHosts"+knownHosts)

    // ITG xx 
    val sftpUser: String = if (RootApp.ftpUser != null && !RootApp.ftpUser.equals("N")) RootApp.ftpUser.toString() else ""

    log.info("Transfer SFTP with User :" + sftpUser)

    l_step = 1
    try {
      val props = new Properties()
      props.setProperty("StrictHostKeyChecking", "false")
      var jsch = new JSch()
      l_step = 2

      // set the Private key
      if (privateKey == null || privateKey.length() < 2) {
        log.warn("SFTP: no private key set!")
      } else {
        log.info("SFTP: Setting identity key: " + privateKey)
        jsch.addIdentity(privateKey)
        log.info("SFTP: ... after setting identity:" + privateKey)
      }
      l_step = 3
      // set the known_hosts if available
      if (knownHosts == null || knownHosts.length() < 2) {
        log.warn("SFTP: no knownhosts set!")
      } else {
        log.info("SFTP: Setting known_hosts if available...")
        log.info("SFTP: ... known_hosts:" + knownHosts)
        jsch.setKnownHosts(knownHosts)
       log.info("SFTP: ... after setting known_hosts:" + knownHosts)
      }
      l_step = 4
      log.debug("Start SFTP connection...")
      val session = jsch.getSession(sftpUser, serverAddress, port)
      log.info("SFTP: ... after getting session:" + session)
      l_step = 5
      log.debug("SFTP session:")
      log.debug(if (session != null) "got session" else "no session")

      session.setUserInfo(new UserInfo() {
        def getPassphrase(): String = { null }
        def getPassword(): String = { null }
        def promptPassword(string: String): Boolean = { false }
        def promptPassphrase(string: String): Boolean = { false }
        def promptYesNo(string: String): Boolean = { true }
        def showMessage(string: String): Unit = {}
      })
      l_step = 6
      log.info("SFTP: ... trying to connect session:" + session)
      session.connect()
      log.info("SFTP: ... connected to session:" + session)
      log.debug("SFTP session established!")
      val chan: ChannelSftp = session.openChannel("sftp").asInstanceOf[ChannelSftp]
      log.debug("SFTP ChannelSftp established!")
      l_step = 7
      log.info("SFTP: ... trying to connect chan:" + chan)
      chan.connect()
      log.info("SFTP: ... connected to chan:" + chan)
      l_step = 8
      scHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, "filename " + filename, "I", null, con)
      // Read file for transfer to FTPClient
      val srcFile = new File(filename);
      val srcFileOk = new File(filename + ".ok")
      scHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, "srcFile " + srcFile, "I", null, con)
      l_step = 9
      val fis = new FileInputStream(srcFile)
      val fisOk = new FileInputStream(srcFileOk)
      log.info("SFTP: ... trying to create fis:" + fis)
      log.info("SFTP: ... trying to create fisOk:" + fisOk)
      l_step = 10
      // Creates the directory, if more than directory have to be created,
      // you must iterate through all paths.
      scHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, "rootDirectory " + rootDirectory, "I", null, con)
      log.info("SFTP: ... trying to create rootDirectory:" + rootDirectory)

      if (rootDirectory != null)
        chan.cd(rootDirectory)
      else
        scHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, "rootDirectory is null", "I", null, con)
      l_step = 11
      scHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, "directory " + directory, "I", null, con)
      if (directory != null && directory.trim().length() > 0) {
        directory = directory + "/"
        log.info("SFTP: ... trying to create directory:" + directory)
        scHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, "directory3 " + directory, "I", null, con)
      }
      l_step = 12
      // Create destination file
      log.debug("SFTP writing file ...")
      scHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, "SFTP writing file ...", "I", null, con)
      scHelperGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_EDI_EXPORT, "fis " + fis + " directory " + directory + " srcFile.getName() " + srcFile.getName() + " ChannelSftp.OVERWRITE " + ChannelSftp.OVERWRITE, "I", null, con)
      log.info("SFTP: ... trying to copy file into directory:" + directory)
      chan.put(fis, directory + srcFile.getName(), ChannelSftp.OVERWRITE)
      log.info("SFTP: ... copy data file into directory completed:" + directory)
      l_step = 13
      try {
        // OK-File Transfer  
        l_step = 14
        log.info("SFTP: ... trying to copy OK file into directory:" + directory)
        chan.put(fisOk, directory + srcFile.getName() + ".ok", ChannelSftp.OVERWRITE)
        log.info("SFTP: ... copy OK data file into directory completed:" + directory)
      } catch {
        case e: Exception => {
          log.error("Exception write ok-file step has failed",e)
          throw e
        }
      }

      l_step = 17
      // Disconnecting from client
      chan.disconnect()
      log.debug("SFTP writing file finished!")
      log.debug("SFTP transfer all done!")
      l_step = 18
      session.disconnect()
    } catch {
      case jse: JSchException => {
        log.error("SFTP Connection failed due to JSchException SFTP_TECHNICAL_ERROR!" + " Failed after this step " + l_step ,jse)
        throw jse
      } case sfe: SftpException => {
        log.error("SFTP Connection failed due to SftpException SFTP_TECHNICAL_ERROR!" + " Failed after this step " + l_step ,sfe)
        throw sfe
      } case ioe: IOException => {
        log.error("SFTP Connection failed due to IOException SFTP_TECHNICAL_ERROR!" + " Failed after this step " + l_step ,ioe)
        throw ioe
      } case e: Exception => {
        log.error("SFTP Connection failed due to Exception SFTP_TECHNICAL_ERROR!" + " Failed after this step " + l_step ,e)
        throw e
      }
    }
  }

  /**Get HO GLN number*/
  def getHoGln(con: Connection): String = {
    val pStmt = con.prepareStatement(hierLfdVonQry)
    var rs: java.sql.ResultSet = null
    var nHoGln = ""
    try {
      val refdate = if (filterEnty != null && filterEnty.ordDate != null) filterEnty.ordDate else DateUtil.getCutOffDate()
    log.info("hierLfdVon generated from C02_parameters" + RootApp.hierLfdVon)
      pStmt.setString(1, RootApp.hierLfdVon)
      pStmt.setDate(2, DateUtil.toSqlDate(refdate))
      rs = pStmt.executeQuery()
      while (rs.next()) nHoGln = rs.getString("nHoGln")
    } catch {
      case e: Exception => log.error("Error retrieving HO GLN" + hierLfdVonQry); throw e
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    nHoGln
  } //end of while	

  def getFileDir(): String = {
    val fileDir = RootApp.isLocal match {
      case true => RootApp.localTmpDir
      case false => RootApp.tempDir
    }
    fileDir
  }

  def getStoreILN(storeNumber: Integer, con: Connection): JBigInteger = {
    val pStmt = con.prepareStatement(storeILNNrQuery)
    var rs: ResultSet = null
    var strILNNr: JBigInteger = null
    try {
      val refdate = if (filterEnty != null && filterEnty.ordDate != null) filterEnty.ordDate else DateUtil.getCutOffDate()
      pStmt.setInt(1, storeNumber)
      pStmt.setDate(2, DateUtil.toSqlDate(refdate))
      rs = pStmt.executeQuery()
      while (rs.next()) {
        strILNNr = if (rs.getString(1) != null) JBigInteger.valueOf(rs.getString(1).toLong) else JBigInteger.valueOf(0)
      }
    } catch {
      case e: Exception => { log.error("Error retrieving while getStoreILN"); throw e }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    }
    strILNNr
  }
  
  /**Get Export Produce Header*/
  def getExportProducerHeader(iln_warenlieferant: String, iln_warenempfaenger: String, iln_store: String, mge_lieferantenkonto: Int, orderNumber: JBigDecimal,
    deliveryDate: Date, errorMessagesList: ListBuffer[String], paxd: Boolean, dsd: Boolean, bbxd_dsd:Boolean,glnInvoice: String, con: Connection ): String = {
    
	var headerRecord = ""
    var specialText:String=""
	var specialTextEng:String=""
    var supplierType:Int=0
    val country = RootApp.countryBasedOnDB
	val scGlue = new SCGlue(filterEnty)
	val isForeignSupplier = scGlue.getSCHelperGlue.checkIsFoerignSupplier(mge_lieferantenkonto)
    country match{
      case "IN" => {
                        supplierType= new MRPUtils().getImportSl(mge_lieferantenkonto, filterEnty.storeHierNo , con)
                        supplierType match {
                          case 1=>//Special Text information is not need for local supplier 
                          case _ =>  specialText=if(RootApp.specialText=="N") "" else RootApp.specialText 
                        }
                      }
      case _ =>    specialText=if(RootApp.specialText=="N") "" else RootApp.specialText  
                   specialTextEng=if(RootApp.specialTextEng=="N") "" else RootApp.specialTextEng	  
      }
                
    try {
      var dateFormatter = new SimpleDateFormat()
      dateFormatter.applyPattern("yyyyMMdd")
      // IM01648593 - HKA 

      var gln_supplier = iln_warenlieferant
      var gln_buyer = iln_warenempfaenger
      var gln_delivery_party = iln_warenempfaenger
      var gln_invoice = iln_warenempfaenger
      var dist_Gln:String = ""
      if(RootApp.isDIST_GLN_DEFAULT.nonEmpty  && !RootApp.isDIST_GLN_DEFAULT.equals("0")) dist_Gln=RootApp.isDIST_GLN_DEFAULT
       else
       {
         RootApp.isDIST_GLN_STEERING match {
           case "1" => dist_Gln= getDist_Gln(con,mge_lieferantenkonto,deliveryDate)
           case "0" => dist_Gln ="0000000000000"
          }
       }


      if (glnInvoice != null) {
        gln_invoice = glnInvoice
      }

      //PAXD
      if (paxd && iln_store == null) {
        //gln_delivery_party = "0";	//IM01849887
        gln_buyer = "0"
      } else if (paxd && iln_store != null) {
        //gln_delivery_party = iln_store;	//IM01849887
        if(bbxd_dsd){
          gln_delivery_party = iln_store //kein DC (und somit kein iln_warenempfaenger) vorhanden deshalb auch hier die ILN Store eintragen
        gln_buyer = iln_store //kein DC vorhanden deshalb auch hier die ILN Store eintragen
      }
        else
        gln_buyer = iln_store //IM01750353 kein DC vorhanden deshalb auch hier die ILN Store eintragen
      } //IM20110778
      //nur DSD
      else if (dsd && iln_store != null) {
        gln_delivery_party = iln_store //kein DC (und somit kein iln_warenempfaenger) vorhanden deshalb auch hier die ILN Store eintragen
        gln_buyer = iln_store //kein DC vorhanden deshalb auch hier die ILN Store eintragen
      }

      if (RootApp.ilnStore != null && !RootApp.ilnStore.equalsIgnoreCase("-1")) gln_buyer = RootApp.ilnStore.toString()

      // start header
      headerRecord = "1"
      // GLN supplier
      headerRecord = headerRecord.concat(FormaterUtil.getLeftFormattedString(gln_supplier, 13, "0"))
      // GLN buyer
      headerRecord = headerRecord.concat(FormaterUtil.getLeftFormattedString(gln_buyer, 13, "0"))
      // GLN delivery party
      headerRecord = headerRecord.concat(FormaterUtil.getLeftFormattedString(gln_delivery_party, 13, "0"))
      // GLN invoice
      headerRecord = headerRecord.concat(FormaterUtil.getLeftFormattedString(gln_invoice, 13, "0"))
      // Supplier number (additional party identification)
      headerRecord = headerRecord.concat(FormaterUtil.getLeftFormattedString(mge_lieferantenkonto.toString(), 7, "0"))
      // Order number
       if(filterEnty.ordType==RootAppConstants.DSD_TYP&&(orderNumber.toString().trim().length()>=9)||(bbxd_dsd&&(orderNumber.toString().trim().length()>=9)))
      headerRecord = headerRecord.concat(FormaterUtil.getLeftFormattedString(orderNumber.toString().trim().takeRight(9), 15, "0"))
      else
      headerRecord = headerRecord.concat(FormaterUtil.getLeftFormattedString(orderNumber.toString(), 15, "0"))
      // Document message date time
      headerRecord = headerRecord.concat(dateFormatter.format(new Date()))
      // Requested delivery date
      headerRecord = headerRecord.concat(dateFormatter.format(deliveryDate))
      // Promotion code
      headerRecord = headerRecord.concat(FormaterUtil.getLeftFormattedString("0", 9, "0"))
      // Distribution GLN
      headerRecord = headerRecord.concat(FormaterUtil.getLeftFormattedString(dist_Gln, 13, "0"))
      // MEC FILLER
      headerRecord = headerRecord.concat(FormaterUtil.getRightFormattedString(" ", 2, " "))
      // MEC ID
      headerRecord = headerRecord.concat(FormaterUtil.getRightFormattedString(" ", 1, " "))
      // Filler
      headerRecord = headerRecord.concat(FormaterUtil.getRightFormattedString(" ", 44, " "))
      /**To control new structure with c02 parameter EDI_NEW_STRUCTURE*/
      RootApp.isEDINewStructureReq match {
        case true => {
      //SPECIAL TEXT
      if (isForeignSupplier == false && specialText != null) {
        headerRecord = headerRecord.concat(FormaterUtil.getRightFormattedString(specialText, 512, " "))
      } else if ( isForeignSupplier == true && specialTextEng != null) {
        headerRecord = headerRecord.concat(FormaterUtil.getRightFormattedString(specialTextEng, 512, " "))
      }else{
        headerRecord = headerRecord.concat(FormaterUtil.getRightFormattedString(" ", 512, " "))
      }
        } 
        case false =>
        /**Old structure have to printed*/
      }
       headerRecord
    } 
    catch {
      case e: Exception => {
        log.error("Error creating EDI header data line, Method getExportProducerHeader(...), Exception", e)
        errorMessagesList.+=("Error creating EDI header data line, Method getExportProducerHeader(...)")
        errorMessagesList.+=("ILN supplier: " + iln_warenlieferant)
        errorMessagesList.+=("ILN DC: " + iln_warenempfaenger)
        errorMessagesList.+=("Order number: " + orderNumber)
        errorMessagesList.+=("Delivery date: " + deliveryDate)
        errorMessagesList.+=("Supplier: " + mge_lieferantenkonto)
        throw e
      }

    }
  }
    
  def getExportProducerLine(orderArticle: OrderArticleEntity, iln_warenempfaenger: String, position: String, orderNumber: JBigDecimal, deliveryDate: Date, buyingPriceEuro: JBigDecimal, slHierarchyNumber: JBigInteger,mrp:BigDecimal, con: Connection,ediEan_kz:String="E"): String = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var lineRecord: String = null
    try {
      // Informations for EANs
      var ean = getEANNumber(orderArticle,deliveryDate,con,ediEan_kz)
      var eankz = "0"
      if (ean.length() > 13) {eankz = ean.substring(0, 1)
 							  ean = ean.substring(1, 14)}
       else ean = FormaterUtil.getLeftFormattedString(ean, 13, "0")
        
      val artNrLief = orderArticle.supplierArticleNumber
      val verp_art = orderArticle.bundleDescriptionStringPart 
      val subSysArticleNumber = orderArticle.subsysArticleNumber 

      var sortenText = ""
      var groessenText = ""
      var articleDescription = ""

     
        pStmt = con.prepareStatement(sortentxtQry)
        pStmt.setInt(1, orderArticle.articleNumber)
        pStmt.setInt(2, orderArticle.variantNumber)
        pStmt.setInt(3, orderArticle.bundleNumber)
        pStmt.setDate(4, DateUtil.toSqlDate(deliveryDate))
        pStmt.setDate(5, DateUtil.toSqlDate(deliveryDate))
        pStmt.setDate(6, DateUtil.toSqlDate(deliveryDate))
        rs = pStmt.executeQuery()
        while (rs.next()) {
          sortenText = if (rs.getString("sorten_text") != null) rs.getString("sorten_text") else ""
          groessenText = if (rs.getString("groessen_text") != null) rs.getString("groessen_text") else ""
          articleDescription = if (rs.getString("art_bez") != null) rs.getString("art_bez") else ""
        } //end of while
      
       if (!RootApp.prefEDILang.isEmpty() && RootApp.prefEDILang != "N") {
        pStmt = con.prepareStatement(artDescForPrefLanguage)
        pStmt.setString(1, RootApp.prefEDILang)
        pStmt.setInt(2, orderArticle.articleNumber)
        pStmt.setDate(3, DateUtil.toSqlDate(deliveryDate))
        rs = pStmt.executeQuery()
        while (rs.next()) {
           if(rs.getString("art_bez") != null) articleDescription = rs.getString("art_bez")
        }
        rs = null
        pStmt = null
        pStmt = con.prepareStatement(sortenGosentxtForPrefLanguage)
        pStmt.setString(1, RootApp.prefEDILang)
        pStmt.setInt(2, orderArticle.articleNumber)
        pStmt.setInt(3, orderArticle.variantNumber)
        pStmt.setDate(4, DateUtil.toSqlDate(deliveryDate))
        rs = pStmt.executeQuery()
        while (rs.next()) {
          if (rs.getString("sorten_text") != null) sortenText = rs.getString("sorten_text")
          if (rs.getString("groessen_text") != null) groessenText = rs.getString("groessen_text")
        } //end of while
      } 
      
     

       val moqDc=scHelperGlue.findMOQMultipleForArticleSuppliers(orderArticle.articleNumber, orderArticle.variantNumber, orderArticle.bundleNumber, orderArticle.supplierNumber, con)
       val orderFactory= moqDc._1
       val multiple= if(moqDc._2) "1" else "0"
      val buyingUnit:BigDecimal={
      var result: BigDecimal = null
      if (orderArticle.actualQuantity != null && orderFactory != null && orderFactory != new BigDecimal(0)) {
      try {
        result = orderArticle.actualQuantity.divide(orderFactory) 
      } catch {
        case e: ArithmeticException => log.error("getBuyingUnitQuantityByDCMOQ", e); result = orderArticle.actualQuantity.divide(orderFactory, BigDecimal.ROUND_UP)
      }
      }
      result
      }  

      lineRecord = "2"
      // GLN buyer
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(iln_warenempfaenger, 13, "0"))
      // Supplier number (additional party identification)
       if(filterEnty.ordType==RootAppConstants.DSD_TYP&&(orderNumber.toString().trim().length()>=9)||(filterEnty.isBBXDDSDSupplier&&((orderNumber.toString().trim().length()>=9))))
       lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(orderNumber.toString().trim().takeRight(9), 15, "0"))
      else
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(orderNumber.toString(), 15, "0"))
      // Position number
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(position, 3, "0"))
      // Global Trade Item Number (EAN/UPC/GTIN) 
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(eankz, 1, "0"))
      // Global Trade Item Number (EAN/UPC/GTIN)
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(ean, 13, "0"))
      // Supplier article number

      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(artNrLief, 12, " "))

      // Metro article number
      if (subSysArticleNumber != null && subSysArticleNumber != 0)
        lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(subSysArticleNumber.toString(), 8, "0"))
        else
        lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString("0", 8, "0"))
      // Colour key
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString("0", 5, "0"))
      // Size key
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString("0", 3, "0"))
      
       val roundedQuantity = ediEan_kz match {
        case "V" => scala.math.BigDecimal(orderArticle.getBundleQuantity()).setScale(2, scala.math.BigDecimal.RoundingMode.HALF_DOWN)
        case "E" => RootApp.ediQtyInPiece  match {
          case "1"=> scala.math.BigDecimal(orderArticle.getBundleQuantity()).setScale(2, scala.math.BigDecimal.RoundingMode.HALF_DOWN)
          case _ => scala.math.BigDecimal(orderArticle.actualQuantity).setScale(2, scala.math.BigDecimal.RoundingMode.HALF_DOWN)
        }
          
        case _ => scala.math.BigDecimal(orderArticle.actualQuantity).setScale(2, scala.math.BigDecimal.RoundingMode.HALF_DOWN)
      }

      
      
      def trimActualQuatity(quatity:String)={    
        if(quatity.length()>9){
          var strArr=quatity.split('.')
          strArr(0).take(6)+"."+strArr(1)
        }
        else
          quatity
      }
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(trimActualQuatity(roundedQuantity.toString()), 9, "0"))

      lineRecord = lineRecord.concat(FormaterUtil.getRightFormattedString(verp_art, 3, " "))
      // Customer order number
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString("0", 8, "0"))

      // MGB article number
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(orderArticle.articleNumber.toString(), 7, "0"))
      // MGB variante
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(orderArticle.variantNumber.toString(), 3, "0"))
      // MGB bundle
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(orderArticle.bundleNumber.toString(), 3, "0"))
      // Article description
      lineRecord = lineRecord.concat(FormaterUtil.getRightFormattedString(articleDescription, 30, " "))
      // Sort description
      lineRecord = lineRecord.concat(FormaterUtil.getRightFormattedString(sortenText, 19, " "))
      // Size description
      lineRecord = lineRecord.concat(FormaterUtil.getRightFormattedString(groessenText, 10, " "))

      if (buyingPriceEuro != null) {
        lineRecord = lineRecord.concat(FormaterUtil.getAmountFormattedString(buyingPriceEuro.toString(), 21, "0"))
      } else {
        lineRecord = lineRecord.concat(FormaterUtil.getAmountFormattedString("0", 21, "0"))
      }
      // Flow type
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString("0", 2, "0"))
      // Promotion id
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString("0", 10, "0"))
      // Promotion code (detail level) WERBEJAHR_TRAEGER_LFDNR
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString("0", 10, "0"))
      /**To control new structure with c02 parameter EDI_NEW_STRUCTURE*/
      RootApp.isEDINewStructureReq match {
        case true => {
      //OrderFactor
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(scala.math.BigDecimal(orderFactory).setScale(1, scala.math.BigDecimal.RoundingMode.HALF_DOWN).toString(), 8, "0"))
      //Multiple
      lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(multiple, 1, " "))
       
       if (buyingUnit != null) {
        val roundedBuyingUnit = scala.math.BigDecimal(buyingUnit).setScale(2, scala.math.BigDecimal.RoundingMode.HALF_DOWN)
        lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(roundedBuyingUnit.toString(), 9, "0"))
          } else {
         lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString("0", 9, "0"))
       }//MRP
        if (mrp != null) {
        lineRecord = lineRecord.concat(FormaterUtil.getAmountFormattedString(mrp.toString(), 21, "0"))
      } else {
        lineRecord = lineRecord.concat(FormaterUtil.getAmountFormattedString("0", 21, "0"))
      } //VAT
      if (orderArticle.VAT != null) {
       lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString(orderArticle.VAT.setScale(3, scala.math.BigDecimal.RoundingMode.HALF_DOWN).toString(), 6, "0"))
          } else {
        lineRecord = lineRecord.concat(FormaterUtil.getLeftFormattedString("0", 6, "0"))
      }
        }
        case false =>
        /**Old structure have to printed*/
      }
      lineRecord
    } catch {
      case sqlE: SQLException => {
        log.error("getExportProducerLine() has failed",sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getExportProducerLine() has failed",e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
  }
  
 def getEANNumber(orderArticle: OrderArticleEntity,delDate:Date,con:Connection,ediEan_kz:String)={
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var ean= "0"
    try{
    if( ediEan_kz =="V"){
        pStmt = con.prepareStatement(ean4VKgebiQry)
      pStmt.setInt(1, orderArticle.articleNumber)
      pStmt.setInt(2, orderArticle.variantNumber)
    
       pStmt.setInt(3, orderArticle.articleNumber)
      pStmt.setInt(4, orderArticle.variantNumber)
      pStmt.setInt(5, orderArticle.bundleNumber)
      pStmt.setDate(6, DateUtil.toSqlDate(delDate))
      pStmt.setInt(7, orderArticle.supplierNumber)
      pStmt.setDate(8, DateUtil.toSqlDate(delDate))
     
      rs = pStmt.executeQuery()
      if (rs.next()) ean =rs.getString("ean")
      } 
    else {
        pStmt = con.prepareStatement(eanQry)
      pStmt.setInt(1, orderArticle.articleNumber)
      pStmt.setInt(2, orderArticle.variantNumber)
      pStmt.setInt(3, orderArticle.bundleNumber)
      pStmt.setInt(4, orderArticle.supplierNumber)
      pStmt.setDate(5, DateUtil.toSqlDate(delDate))
     
      rs = pStmt.executeQuery()
      if (rs.next()) ean =rs.getString("ean")
     
    }
    }
    catch {
      case sqlE: SQLException => {
        log.error("getEANNumber() has failed",sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getEANNumber() has failed",e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    ean
  }
  
   def getEdiEANKZ(suppNo: Int,con:Connection) = {
    val ean_kz = "select ean_kz from (SELECT distinct ean_kz FROM li_edi where lief_nr = ? and trunc(sysdate) between  gueltig_ab and gueltig_bis and natyp='40' and edi_stat='P' order by ean_kz ) where rownum=1"
    var pStmt:PreparedStatement = null
    var rs: ResultSet = null
    var ediean_kz  = ""
    try {
      pStmt = con.prepareStatement(ean_kz)
      pStmt.setInt(1, suppNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        ediean_kz = rs.getString("ean_kz")     
      }  
    } catch {
      case sqlE: SQLException => {
        log.error("ean_kz failed", sqlE)
      }
      case e: Exception => {
        log.error("ean_kz failed", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
    ediean_kz
  } 
 
  /**Getting outMGIFileName and Country Specific encodingCharset*/
  def getOMGIFileNameNdCharSet(fileDir: String, dateStamp: String, dsdOrderNumber: JBigDecimal, country: String, con: Connection) = {
    var outMGIFileName: String = null
    if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.BBXD_TYP && filterEnty != null)
      outMGIFileName = fileDir + "ufmxd_" + filterEnty.userID + "_BBXD_" + filterEnty.projectID.toString() + "_" + dateStamp + ".data"
    else if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.RUSH_TYP)
      outMGIFileName = fileDir + "ufmxd_" + filterEnty.userID + "_RUSH_" + dateStamp + ".data"
    else if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.STOC_TYP)
      outMGIFileName = fileDir + "ufmxd_" + filterEnty.userID + "_STOCK_" + dateStamp + ".data"
    else if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.DSD_TYP)
      outMGIFileName = fileDir + "ufmxd_" + filterEnty.userID + "_DSD_" + dsdOrderNumber + "_" + dateStamp + ".data"
    else
      outMGIFileName = fileDir + "ufmxd_" + filterEnty.userID + "_" + dateStamp + ".data"

    val encodingCharset = country match {
      case "RU" => "ISO8859_5"
      case "KZ" => "UTF-8"
      case "TR" => "Cp1026"
      case "PL"|"HU" => "ISO8859_2"
      case "UA" => "UTF-8"
      case "CZ" => "Windows-1250"
      case "SK" => "Windows-1250"
      case "BG"|"RS"| "HR"| "MD" => "UTF-8"
      case "JP" => "Shift_JIS"
      case _    => "ISO8859_1" //Standard encoding
    }
    (outMGIFileName, encodingCharset)
  }

  /** To get iln_nr Number of Supplier*/
  def getiln_warenempfaengerNumber(con: Connection, supplierNumberDC: Int, deliveryDate: Date, errorMessagesList: ListBuffer[String]) = {
    var iln_warenempfaenger = new String()
    try {
      // Informations of distribution centers
      var pstmt: PreparedStatement = null
      pstmt = con.prepareStatement(DCInfoQuery)
      pstmt.setInt(1, supplierNumberDC) // VLUserId
      pstmt.setDate(2, DateUtil.toSqlDate(deliveryDate)) // valid from
      pstmt.setDate(3, DateUtil.toSqlDate(deliveryDate)) // valid from
      pstmt.setDate(4, DateUtil.toSqlDate(deliveryDate)) // valid from
      var rs = pstmt.executeQuery()
      var DCInfoList = ListBuffer[String]()
      while (rs.next()) {
        DCInfoList.+=(rs.getString("iln_nr"))
      }

      if (DCInfoList.size > 0) {
        iln_warenempfaenger = DCInfoList(0)
      }

    } catch {
      case e: Exception => {
        log.error("EDI Headerdata: Error getting ILN number for DC",e)
        errorMessagesList.+=("EDI Headerdata: Error getting ILN number for DC:" + supplierNumberDC)
        throw e
      }
    }
    iln_warenempfaenger
  }
  
  /* Getting New Deliveryday Dc instead order DC */ 
  def getDeliverDayDc(dcNum:Int, suppNo:Int):Int = {
      val con = RootApp.datasource.getConnection() 
      var pStmt: PreparedStatement = null
      var rs: ResultSet = null
      var deldayDC= 0
    try { 
       pStmt = con.prepareStatement("SELECT OD.ORD_DC, OD.ORD_DC_NAME, OD.DEL_DC, OD.DEL_DC_NAME, OD.COMM_SUPP, OD.COMM_SUPP_NAME FROM ZB_ORDER_DELIVERY_DC_SUPP OD where 1=1 AND  OD.ORD_DC =?  AND  OD.COMM_SUPP = ? " )
      pStmt.setInt(1, dcNum)
      pStmt.setInt(2, suppNo)
      rs = pStmt.executeQuery()
      while (rs.next()) {
       deldayDC = rs.getInt("DEL_DC")
      } //end of while     
    } catch {
      case sqlE: Exception => {
        log.error("Searching  Delivery day DC for EDI is failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Searching  Delivery day DC for EDI is failed:" ,e)
        throw e
      }
          
    }
    finally {
      if (con != null) con.close()
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close() 
    }
  deldayDC
  }
  
  /**To get EdiKz and iln_warenlieferant values */
  def getEdiKzNdiln_warenlieferant(con: Connection, supplierNumber: Int, deliveryDate: Date, errorMessagesList: ListBuffer[String]) = {
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var iln_warenlieferant = ""
    var ediKZ: Long = 0
    try {
      pstmt = con.prepareStatement(supplierEdiInfoQuery)
      pstmt.setInt(1, supplierNumber) // VLUserId
      pstmt.setDate(2, DateUtil.toSqlDate(deliveryDate)) // valid from
      pstmt.setDate(3, DateUtil.toSqlDate(deliveryDate)) // valid from
      pstmt.setDate(4, DateUtil.toSqlDate(deliveryDate)) // valid from
      rs = pstmt.executeQuery()
      var supInfoList = ListBuffer[String]()
      while (rs.next()) {
        supInfoList.+=(rs.getString("iln_nr") + "," + rs.getInt("edi_kz"))
      }

      if (supInfoList.size > 0) {
        var supInfo = supInfoList(0).split(",")
        iln_warenlieferant = supInfo(0)
        ediKZ = supInfo(1).toLong
      }
    } catch {
      case e: Exception => {
        log.error("EDI Headerdata: Error getting ILN number for supplier",e)
        errorMessagesList.+=("EDI Headerdata: Error getting ILN number for supplier: " + supplierNumber)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
    (ediKZ, iln_warenlieferant)
  }

  /**  decode InputStream*/

  def decode(encodedString: String, key: String): String = {
    val decode = new BASE64Decoder().decodeBuffer(encodedString)
    var is: InputStream = new ByteArrayInputStream(decode)
    new String(decodeString(is, key))
  }

  /**  Decode CipherInputStream*/
  def decodeString(is: InputStream, pass: String): Array[Byte] = {
    val c = Cipher.getInstance("DES")
    val k = new SecretKeySpec(pass.getBytes(), "DES")
    c.init(Cipher.DECRYPT_MODE, k)
    val bos = new ByteArrayOutputStream()
    val cis = new CipherInputStream(is, c)
    var b = 0
    while (cis.read() != -1) {
      b = cis.read()
      bos.write(b)
    }
    cis.close()
    bos.toByteArray()
  }
  
  /**To get distGln value */
  def getDist_Gln(con: Connection, supplierNumber: Int, deliveryDate: Date) = {
    var pstmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var suppDistGln= "0"    
    try {
      pstmt = con.prepareStatement(distGlnQuery)
     
      pstmt.setDate(1, DateUtil.toSqlDate(deliveryDate)) // valid from
      pstmt.setInt(2, supplierNumber) 
      rs = pstmt.executeQuery()
      
      while (rs.next()) {
        suppDistGln=rs.getString("DIST_GLN") 
      }

    } catch {
      case e: Exception => {
        log.error("EDI Headerdata: Error getting Dist_Gln number for supplier",e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
    suppDistGln
  }
  
  /**Get DataForExportEDI PreOrders*/
  def getDataForExportEDIPreOrders(preOrders: ListBuffer[OrderEntity], con: Connection): ListBuffer[OrderArticleEntity] = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    try {
      val orderdArticleData = ListBuffer[OrderArticleEntity]()
      var preOrderNumbers = new StringBuffer()
      preOrders.foreach(ele => {
        preOrderNumbers.append(ele.preOrderNumber.toString() + ", ")
      })
      preOrderNumbers.delete(preOrderNumbers.length() - 2, preOrderNumbers.length() - 1)

      pStmt = con.prepareStatement(preOrderEDI(preOrderNumbers.toString()))
      log.debug("Query for EDI Data Export  preOrderEDIQry:" + preOrderEDI(preOrderNumbers.toString()))
      /** set the input values */
      rs = pStmt.executeQuery()

      while (rs.next()) {

        val ordentity = OrderArticleEntity()
        ordentity.articleNumber_=(rs.getInt(5))
        ordentity.variantNumber_=(rs.getInt(6))
        ordentity.bundleNumber_=(rs.getInt(7))
        ordentity.subsysArticleNumber_=(if (rs.getString(10) != null) new JBigInteger(rs.getString(10)) else null)
        ordentity.actualQuantity_=(rs.getBigDecimal(8))
        ordentity.supplierNumberDC_=(rs.getInt(2))
        ordentity.dcNumber_=(rs.getInt(2))
        ordentity.orderNumber_=(rs.getBigDecimal(1))
        ordentity.actualBuyingPrice_=(rs.getBigDecimal(9))
        ordentity.emptyArticle_=(false)
        ordentity.slHierarchyNumber_=(JBigInteger.valueOf(rs.getInt(11)))
        ordentity.deliveryDate_=(DateUtil.toUtilDate(rs.getDate(4)))
        ordentity.supplierNumber_=(rs.getInt(3))
        ordentity.paxd_=(false)
        orderdArticleData.+=(ordentity)

      } //end of while	
      orderdArticleData

    } catch {
      case sqlE: SQLException => {
        log.error("getDataForExportEDIPreOrders()  failed",sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getDataForExportEDIPreOrders()  failed",e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
    } //end of finally
  }

  def getDataForExportEDI_BBXD_RUSH(selectedSuppliers: ListBuffer[Integer], filterEnty: SCFilterEntity, con: Connection): ListBuffer[OrderArticleEntity] = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      val orderdArticleData = ListBuffer[OrderArticleEntity]()
      var supplierNumbers = new StringBuffer("0,")

      selectedSuppliers.foreach(ele => {
        supplierNumbers.append(ele)
        supplierNumbers.append(",")
      })

      if (supplierNumbers != null && supplierNumbers.length() > 0) {
        supplierNumbers.delete(supplierNumbers.length() - 1, supplierNumbers.length())
      }

      var getBBXDEDIDataQry = new String()

      if (filterEnty.ordType != null && getOrderTypeNum(filterEnty.ordType) == RootAppConstants.ORDER_TYPE_BBXD_ORDER) {
          getBBXDEDIDataQry = getBBXD_DataQry(supplierNumbers.toString())
          log.info("getBBXDEDIDataQry " + getBBXDEDIDataQry)
          pstmt = con.prepareStatement(getBBXDEDIDataQry)
          pstmt.setString(1, RootAppConstants.ORDER_TYPE_BBXD_SUPPLIER_ORDER_STRING_UFMPLUS)
          pstmt.setInt(2, filterEnty.cutoffTime)
          pstmt.setString(3, RootAppConstants.STATUS_NEW)
          pstmt.setString(4, RootAppConstants.STATUS_NOTIFIED)
          pstmt.setDate(5, DateUtil.toSqlDate(filterEnty.ordDate))
          pstmt.setDate(6, DateUtil.toSqlDate(filterEnty.deliveryDate))
          pstmt.setLong(7, filterEnty.projectID)

        rs = pstmt.executeQuery()

        while (rs.next()) {

          val ordentity = OrderArticleEntity()
          ordentity.articleNumber_=(rs.getInt(5))
          ordentity.variantNumber_=(rs.getInt(6))
          ordentity.bundleNumber_=(rs.getInt(7))
          ordentity.subsysArticleNumber_=(if (rs.getString(10) != null) new JBigInteger(rs.getString(10)) else null)
          ordentity.actualQuantity_=(rs.getBigDecimal(8))
          ordentity.supplierNumberDC_=(rs.getInt(2))
          ordentity.dcNumber_=(rs.getInt(2))
          ordentity.orderNumber_=(rs.getBigDecimal(1))
          ordentity.actualBuyingPrice_=(rs.getBigDecimal(9))
          ordentity.emptyArticle_=(false)
          ordentity.slHierarchyNumber_=(JBigInteger.valueOf(vlHierLfd))
          ordentity.deliveryDate_=(DateUtil.toUtilDate(rs.getDate(4)))
          ordentity.supplierNumber_=(rs.getInt(3))
          ordentity.storeILNNumber_=(null)
          ordentity.paxd_=(false)
          orderdArticleData.+=(ordentity)

        } //end of while	

      } else if (filterEnty.ordType != null && getOrderTypeNum(filterEnty.ordType) == RootAppConstants.ORDER_TYPE_RUSH_ORDER) {

        pstmt = con.prepareStatement(getBBXDRUSHEDIQry(supplierNumbers.toString()) + getClauseForBBXDRUSHEDI(filterEnty.cutoffTime))

        pstmt.setDate(1, DateUtil.toSqlDate(filterEnty.ordDate))
          pstmt.setString(2, RootAppConstants.ORDER_TYPE_RUSH_SUPPLIER_ORDER_STRING_UFMPLUS)

        rs = pstmt.executeQuery()

        while (rs.next()) {

          val ordentity = OrderArticleEntity()
          ordentity.articleNumber_=(rs.getInt(5))
          ordentity.variantNumber_=(rs.getInt(6))
          ordentity.bundleNumber_=(rs.getInt(7))
          ordentity.subsysArticleNumber_=(if (rs.getString(10) != null) new JBigInteger(rs.getString(10)) else null)
          ordentity.actualQuantity_=(rs.getBigDecimal(8))
          ordentity.supplierNumberDC_=(rs.getInt(2))
          ordentity.dcNumber_=(rs.getInt(2))
          ordentity.orderNumber_=(rs.getBigDecimal(1))
          ordentity.actualBuyingPrice_=(rs.getBigDecimal(9))
          ordentity.emptyArticle_=(false)
          ordentity.slHierarchyNumber_=(JBigInteger.valueOf(rs.getInt(11)))
          ordentity.deliveryDate_=(DateUtil.toUtilDate(rs.getDate(4)))
          ordentity.supplierNumber_=(rs.getInt(3))
          ordentity.storeILNNumber_=(null)
          ordentity.paxd_=(false)
          orderdArticleData.+=(ordentity)

        } //end of while	
      }
      orderdArticleData
    } catch {
      case sqlE: SQLException => {
        log.error("getDataForExportEDI_BBXD_RUSH() operation isfailed",sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getDataForExportEDI_BBXD_RUSH() operation is failed",e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
  }

  /**Get Clause For BBXDRUSH EDI */

  def getClauseForBBXDRUSHEDI(orderCycle: Int): String = {
    var queryStringBuffer = new StringBuffer()

    if (filterEnty.projectID != 0) {
      queryStringBuffer.append(" AND projArt.projekt_xd_id =" + filterEnty.projectID)
      queryStringBuffer.append(" AND stoc.projekt_xd_id = " + filterEnty.projectID)
    }
    if (filterEnty.deliveryDate != null)
      queryStringBuffer.append(" AND stoc.liefer_dat = \'" + DateUtil.getQueryDate(filterEnty.deliveryDate) + "\'")
    if (filterEnty.puar != 0)
      queryStringBuffer.append(" AND eksg.eksg =" + filterEnty.puar)
    if (filterEnty.dcNo != 0)
      queryStringBuffer.append(" AND stoc.lager_lief_nr =" + filterEnty.dcNo)
    if (orderCycle == 0 || (orderCycle != 0 && orderCycle.intValue() == 3)) {
      queryStringBuffer.append("AND (stoc.erste_zweite_lief_kz = 1 or stoc.erste_zweite_lief_kz = 2) ")
    } else {
      queryStringBuffer.append(" AND AND stoc.erste_zweite_lief_kz =" + orderCycle)
    }
    queryStringBuffer.append(" AND (zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) > 0 ")
    queryStringBuffer.append(" GROUP BY stoc.bestell_nr , stoc.lager_lief_nr ,	stoc.lief_nr , trunc(stoc.liefer_dat) , projArt.art_nr , projArt.var , projArt.gebi_nr ,  zlb.ek_preis_eur , zlb.subsys_art_nr")
    queryStringBuffer.append(" ORDER BY stoc.bestell_nr ")

    queryStringBuffer.toString()
  } //end of getClauseForBBXDRUSHEDI

  /**Get Order Type Number*/

  def getOrderTypeNum(ordType: String): Int = {
    ordType match {
      case RootAppConstants.BBXD_TYP => RootAppConstants.ORDER_TYPE_BBXD_ORDER
      case RootAppConstants.RUSH_TYP => RootAppConstants.ORDER_TYPE_RUSH_ORDER
    }
  }

  /**Get the file name and time stamp*/
  def getFileDirAndTime(hostname: String, errorMessagesList: ListBuffer[String]): (String, String) = {
    try {
      var fileDir = getFileDir
      var creationDate = Calendar.getInstance()
      val month = creationDate.get(Calendar.MONTH) + 1
      val dateStamp = creationDate.get(Calendar.YEAR) + "_" + month + "_" + creationDate.get(Calendar.DAY_OF_MONTH) + "_" + creationDate.get(Calendar.HOUR_OF_DAY) + "_" +
        creationDate.get(Calendar.MINUTE) + "_" + creationDate.get(Calendar.SECOND)
      /* EDI file directory path is Based on the application hosting server (local/Unix)*/
      if (hostname != null && (hostname.trim().contains("localhost") || hostname.trim().contains("127.0.0.1"))) {
        //fileDir = RootApp.localTmpDir
        if (fileDir == null || fileDir.equalsIgnoreCase("N"))
          errorMessagesList.+=("No C02-Parameter " + RootAppConstants.PAR_LOCAL_TMP_DIR + " defined!")
      } else if (fileDir == null || fileDir.equalsIgnoreCase("N")) errorMessagesList.+=("No C02-Parameter " + RootAppConstants.PARAM_TMP_DIR + " defined!")
      // else fileDir = RootApp.tempDir

      // Check if fileDir ends with a separator. If not add it to the path.
      if (fileDir != null && !fileDir.equalsIgnoreCase("N") && !fileDir.endsWith(RootAppConstants.UNIX_FILE_SEPARATOR)) {
        fileDir = fileDir + RootAppConstants.UNIX_FILE_SEPARATOR
      }
      log.info("Application Hosting Server: " + hostname + "	EDI fileDir:" + fileDir);
      (fileDir, dateStamp)
    } catch {
      case e: Exception => {
        log.error("Error preparing EDI export",e)
        errorMessagesList.+=("Error preparing EDI export")
        throw e
      }
    }
  }
  /**Load EDI information based on data type*/
  def loadEDIInfoData(selectedSuppliers: ListBuffer[SCEntity], preOrders: ListBuffer[OrderEntity], dsdOrderArticles: ListBuffer[OrderArticleEntity],orderArticles: ListBuffer[OrderArticleEntity], con: Connection): ListBuffer[OrderArticleEntity] = {
    val selectedSupplierNumbers = ListBuffer[Integer]()
    val selectedPAXDSupplierNumbers = ListBuffer[Integer]()
    var exportDataList = ListBuffer[OrderArticleEntity]()
     var preOrderList = ListBuffer[OrderArticleEntity]()

    if(preOrders != null){
    preOrders.foreach{ ele =>
      preOrderList.++=(ele._getOrderArticleList())
    }
    }
    if (selectedSuppliers != null) {
      selectedSuppliers.foreach(supplier => {
        if (supplier.supNo != 0 && supplier.isPaxdSupplier||filterEnty.isBBXDDSDSupplier)
          selectedPAXDSupplierNumbers.+=(supplier.supNo.intValue())
        else if (supplier.supNo != 0 && !supplier.isPaxdSupplier||filterEnty.isBBXDDSDSupplier)
          selectedSupplierNumbers.+=(supplier.supNo.intValue())
      })
    }

    try {
      if (filterEnty != null && filterEnty.ordType != null && (filterEnty.ordType == RootAppConstants.BBXD_TYP || filterEnty.ordType == RootAppConstants.RUSH_TYP) && selectedSuppliers != null) {
      if (selectedPAXDSupplierNumbers.size > 0) exportDataList = orderArticles
      //.++=(getDataForExportEDI_PAXD_BBXD_RUSH(selectedPAXDSupplierNumbers, filterEnty, con))
         else if (selectedSupplierNumbers.size > 0) exportDataList = orderArticles
         //.++=(getDataForExportEDI_BBXD_RUSH(selectedSupplierNumbers, filterEnty, con))
      } else if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.STOC_TYP && preOrders != null && !preOrders.isEmpty) {
        exportDataList = preOrderList
        //.++=(getDataForExportEDIPreOrders(preOrders, con))
      }else if (filterEnty.ordType != null && filterEnty.ordType == RootAppConstants.DSD_TYP && dsdOrderArticles != null && !dsdOrderArticles.isEmpty) {
        dsdOrderArticles.foreach(ordArt => {
          ordArt.storeILNNumber = (getStoreILN(filterEnty.sid, con))
        })
        exportDataList.++=(dsdOrderArticles)
      }
    } catch {
      case e: Exception => {
        log.error("Error getting EDI export data",e)
        throw e
      }
    }
    exportDataList
  }

  /**Get Data For ExportEDI_PAXD_BBXD_RUSH*/
  def getDataForExportEDI_PAXD_BBXD_RUSH(selectedSuppliers: ListBuffer[Integer], filterEnty: SCFilterEntity, con: Connection): ListBuffer[OrderArticleEntity] = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    try {
      val orderdArticleData = ListBuffer[OrderArticleEntity]()
      var supplierNumbers = new StringBuffer("0,")

      selectedSuppliers.foreach(ele => {
        supplierNumbers.append(ele)
        supplierNumbers.append(",")
      })

      if (supplierNumbers != null && supplierNumbers.length() > 0) {
        supplierNumbers.delete(supplierNumbers.length() - 1, supplierNumbers.length())
      }

      var ediBBXDPAXDQry = new String()

      if (filterEnty.ordType != null && getOrderTypeNum(filterEnty.ordType) == RootAppConstants.ORDER_TYPE_BBXD_ORDER) {
          ediBBXDPAXDQry = getPAXD_BBXD_DataQry(supplierNumbers.toString())
          log.debug("Get EDI articles data for PAXD suppliers newQry : " + ediBBXDPAXDQry)
          pstmt = con.prepareStatement(ediBBXDPAXDQry)
          pstmt.setString(1, RootAppConstants.BBST_TYP)
          pstmt.setString(2, RootAppConstants.BBSU_TYP)
          pstmt.setInt(3, filterEnty.cutoffTime)
          pstmt.setString(4, RootAppConstants.STATUS_NEW)
          pstmt.setString(5, RootAppConstants.STATUS_NOTIFIED)
          pstmt.setDate(6, DateUtil.toSqlDate(filterEnty.ordDate))
          pstmt.setDate(7, DateUtil.toSqlDate(filterEnty.deliveryDate))
          pstmt.setLong(8, filterEnty.projectID)
        rs = pstmt.executeQuery()

        while (rs.next()) {

          val ordentity = OrderArticleEntity()
          ordentity.articleNumber_=(rs.getInt(5))
          ordentity.variantNumber_=(rs.getInt(6))
          ordentity.bundleNumber_=(rs.getInt(7))
          ordentity.subsysArticleNumber_=(if (rs.getString(10) != null) new JBigInteger(rs.getString(10)) else null)
          ordentity.actualQuantity_=(rs.getBigDecimal(8))
          ordentity.supplierNumberDC_=(rs.getInt(2))
          ordentity.orderNumber_=(rs.getBigDecimal(1))
          ordentity.actualBuyingPrice_=(rs.getBigDecimal(9))
          ordentity.emptyArticle_=(false)
          ordentity.slHierarchyNumber_=(JBigInteger.valueOf(rs.getInt(12)))
          ordentity.deliveryDate_=(DateUtil.toUtilDate(rs.getDate(4)))
          ordentity.supplierNumber_=(rs.getInt(3))
           ordentity.storeILNNumber_=(rs.getBigDecimal(11).toBigInteger())
          ordentity.setPaxd(true)
          orderdArticleData.+=(ordentity)

        } //end of while	

      } else if (filterEnty.ordType != null && getOrderTypeNum(filterEnty.ordType) == RootAppConstants.ORDER_TYPE_RUSH_ORDER) {

        pstmt = con.prepareStatement(getPAXDBBXDRUSHEDIQry(supplierNumbers.toString()) +  getClauseForPAXDBBXDRUSHEDI(filterEnty.cutoffTime))
        pstmt.setDate(1, DateUtil.toSqlDate(filterEnty.ordDate))
          pstmt.setString(2, RootAppConstants.ORDER_TYPE_RUSH_SUPPLIER_ORDER_STRING_UFMPLUS)
        rs = pstmt.executeQuery()

        while (rs.next()) {

          val ordentity = OrderArticleEntity()
          ordentity.articleNumber_=(rs.getInt(5))
          ordentity.variantNumber_=(rs.getInt(6))
          ordentity.bundleNumber_=(rs.getInt(7))
          ordentity.subsysArticleNumber_=(if (rs.getString(10) != null) new JBigInteger(rs.getString(10)) else null)
          ordentity.actualQuantity_=(rs.getBigDecimal(8))
          ordentity.supplierNumberDC_=(rs.getInt(2))
          ordentity.orderNumber_=(rs.getBigDecimal(1))
          ordentity.actualBuyingPrice_=(rs.getBigDecimal(9))
          ordentity.emptyArticle_=(false)
          ordentity.slHierarchyNumber_=(JBigInteger.valueOf(rs.getInt(12)))
          ordentity.deliveryDate_=(DateUtil.toUtilDate(rs.getDate(4)))
          ordentity.supplierNumber_=(rs.getInt(3))
          ordentity.storeILNNumber_=(rs.getBigDecimal(11).toBigInteger())
          ordentity.setPaxd(true)
          orderdArticleData.+=(ordentity)

        } //end of while	
      }
      orderdArticleData
    } catch {
      case sqlE: SQLException => {
        log.error("getDataForExportEDI_PAXD_BBXD_RUSH() operation isfailed",sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("getDataForExportEDI_PAXD_BBXD_RUSH() operation is failed",e)
        throw e
      }
    } finally {
      if (pstmt != null) pstmt.close()
      if (rs != null) rs.close()
    } //end of finally
  }

  /***Get Clause For PAXDBBXD RUSH EDI*/

  def getClauseForPAXDBBXDRUSHEDI(orderCycle: Int): String = {
    var queryStringBuffer = new StringBuffer()

    if (filterEnty.projectID != 0) {
      queryStringBuffer.append(" AND projArt.projekt_xd_id =" + filterEnty.projectID)
      queryStringBuffer.append(" AND stoc.projekt_xd_id = " + filterEnty.projectID)
    }
    if (filterEnty.deliveryDate != null)
      queryStringBuffer.append(" AND stoc.liefer_dat =  \'" + DateUtil.getQueryDate(filterEnty.deliveryDate) + "\'")
    if (filterEnty.puar != 0)
      queryStringBuffer.append(" AND eksg.eksg =" + filterEnty.puar)
    if (filterEnty.dcNo != 0)
      queryStringBuffer.append(" AND stoc.lager_lief_nr =" + filterEnty.dcNo)
    if (orderCycle == 0 || (orderCycle != 0 && orderCycle.intValue() == 3)) {
      queryStringBuffer.append("AND (stoc.erste_zweite_lief_kz = 1 or stoc.erste_zweite_lief_kz = 2) ")
    } else {
      queryStringBuffer.append(" AND AND stoc.erste_zweite_lief_kz =" + orderCycle)
    }
    queryStringBuffer.append(" AND (zbv.akt_menge_1 + zbv.akt_menge_2 + zbv.akt_menge_3 + zbv.akt_menge_4) > 0 ")
    queryStringBuffer.append(" GROUP BY stoc.bestell_nr , stoc.lager_lief_nr ,	stoc.lief_nr , trunc(stoc.liefer_dat) , projArt.art_nr , projArt.var , projArt.gebi_nr ,  zlb.ek_preis_eur , zlb.subsys_art_nr , stores.bbnnr")
    queryStringBuffer.append(" ORDER BY stoc.bestell_nr ")

    queryStringBuffer.toString()
  } //end of getClauseForBBXDRUSHEDI


  /**Get BBXDRUSH EDI Query*/

  def getBBXDRUSHEDIQry(supplierNumbers: String): String = {
    val BBXDRUSHEDIQry = """ SELECT DISTINCT stoc.bestell_nr as col_0_0_,
						                stoc.lager_lief_nr as col_1_0_,
						                stoc.lief_nr as col_2_0_, 
						                trunc(stoc.liefer_dat) as col_3_0_,
						                projArt.art_nr as col_4_0_,
						                projArt.var as col_5_0_, 
						                projArt.gebi_nr as col_6_0_, 
						                sum(zbv.akt_menge_1+zbv.akt_menge_2+zbv.akt_menge_3+zbv.akt_menge_4) as col_7_0_, nvl(zlb.ek_preis_eur,0) as col_8_0_, nvl(zlb.subsys_art_nr,0) as col_9_0_, 0 as col_10_0_
						            FROM zb_bestellung stoc
						                ,zb_bkz_verteilung  zbv
						                ,zb_bestellung dist
						                ,ZB_PROJEKTARTIKEL_XD projArt
						                ,ZB_PROJEKTE_XD proj
						                ,ZB_EKSG_XD eksg
						                ,zb_lief_bestellung zlb
						            WHERE 1=1 
						                and dist.tid = zbv.tid 
						                and stoc.tid = zlb.tid 
						                and zlb.tid  = zbv.tid_lief 
						                and zlb.projektartikel_xd_id = zbv.projektartikel_xd_id 
						                and zbv.projektartikel_xd_id = projArt.projektartikel_xd_id 
						                and projart.projekt_xd_id    = proj.projekt_xd_id 
						                and proj.eksg_xd_id          = eksg.eksg_xd_id  
						                and stoc.bestell_dat = trunc(?)
						                AND stoc.bestell_typ = ?
						                AND stoc.lief_nr IN (""" + supplierNumbers + """)
							    	    AND stoc.bestell_status IN ('""" + RootAppConstants.STATUS_ORDER_NEW + """','""" + RootAppConstants.STATUS_ORDER_NOTIFIED + """')
   				"""
    BBXDRUSHEDIQry
  }

  /**  Get PAXDBBXDRUSH EDI Query*/

  def getPAXDBBXDRUSHEDIQry(supplierNumbers: String): String = {

    val PAXDBBXDRUSHEDIQry = """ SELECT DISTINCT stoc.bestell_nr ,
						                stoc.lager_lief_nr ,
						                stoc.lief_nr, 
						                trunc(stoc.liefer_dat) ,
						                projArt.art_nr ,
						                projArt.var , 
						                projArt.gebi_nr , 
						                sum(zbv.akt_menge_1+zbv.akt_menge_2+zbv.akt_menge_3+zbv.akt_menge_4) , 
						                nvl(zlb.ek_preis_eur,0) , nvl(zlb.subsys_art_nr,0) ,
						                stores.bbnnr as storeILNNumber,0 
						            FROM zb_bestellung stoc
						                ,zb_bkz_verteilung  zbv
						                ,zb_bestellung dist
						                ,ZB_PROJEKTARTIKEL_XD projArt
						                ,ZB_PROJEKTE_XD proj
						                ,ZB_EKSG_XD eksg
						                ,zb_lief_bestellung zlb
						                ,zb_rt_bkz2_view stores
						            WHERE 1=1 
						                AND dist.tid = zbv.tid 
						                AND stoc.tid = zlb.tid 
						                AND zlb.tid  = zbv.tid_lief 
						                AND stores.HIER_LFD = dist.HIER_LFD
						                AND zlb.projektartikel_xd_id = zbv.projektartikel_xd_id 
						                AND zbv.projektartikel_xd_id = projArt.projektartikel_xd_id 
						                AND projart.projekt_xd_id    = proj.projekt_xd_id 
						                AND proj.eksg_xd_id          = eksg.eksg_xd_id  
						                AND stoc.bestell_dat = trunc(?)
						                AND stoc.bestell_typ = ?
						                AND stoc.lief_nr IN (""" + supplierNumbers + """)
							    	    AND stoc.bestell_status IN ('""" + RootAppConstants.STATUS_ORDER_NEW + """','""" + RootAppConstants.STATUS_ORDER_NOTIFIED + """')
   				"""
    PAXDBBXDRUSHEDIQry
  }

  val hierLfdVonQry = """ select BBNNR as nHoGln
    						   from zb_rt_bkz2_view t 
    						   where t.hier_lfd = ?
    						   and trunc(?) between t.gueltig_ab and t.gueltig_bis
    				"""
  val storeILNNrQuery = """ SELECT DISTINCT sto.bbnnr as storeILNNumber
		 							FROM zb_rt_bkz2_view sto
        							WHERE sto.bkz = ?
                      and trunc(?) between sto.gueltig_ab and sto.gueltig_bis
        						"""

  val supplierEdiInfoQuery = """ SELECT iln_nr , edi_kz FROM zb_lieferant_view
								 WHERE lief_nr = ?
								 AND ? BETWEEN komm_partner_gueltig_ab AND komm_partner_gueltig_bis
								 AND ? BETWEEN adress_gueltig_ab AND adress_gueltig_bis
								 AND ? BETWEEN lm8_gueltig_ab AND lm8_gueltig_bis
		  					"""

  val DCInfoQuery = """ 
								SELECT iln_nr FROM zb_lieferant_view
								 WHERE lief_nr = ?
								 AND ? BETWEEN komm_partner_gueltig_ab AND komm_partner_gueltig_bis
								 AND ? BETWEEN adress_gueltig_ab AND adress_gueltig_bis
								 AND ? BETWEEN lm8_gueltig_ab AND lm8_gueltig_bis
								
  					"""

  val eanQry = """ SELECT ean 
    									FROM ma_ean_best_dat best 
		  								WHERE best.art_nr = ? 
		  									AND best.var = ? 
		  									AND best.gebi_nr = ? 
		  									AND best.lief_nr = ? 
		  									AND ? BETWEEN best.gueltig_ab AND best.gueltig_bis
                        and rownum=1
    						"""
  val ean4VKgebiQry = """ SELECT ean 
                      FROM ma_ean_best_dat best 
                      WHERE best.art_nr = ? 
                        AND best.var = ? 
                        AND best.gebi_nr = zb300k01.getVkGebiNr(?,?,?,?)
                        AND best.lief_nr = ? 
                        AND ? BETWEEN best.gueltig_ab AND best.gueltig_bis
                        and rownum=1
                """
  val artSuplrQry = """	SELECT art_nr_lief 
    									FROM ma_var_ek_gebi_lief_dat
		   									WHERE art_nr = ? 
		   									AND var = ? 
		   									AND gebi_nr = ? 
		   									AND lief_nr = ? 
		   									AND trunc(?) BETWEEN gueltig_ab AND gueltig_bis
    				"""
  val sortentxtQry = """ SELECT sorten_text, 
    									groessen_text, 
    									art_bez 
    									FROM zb_artikel_view 
		  									WHERE art_nr = ? 
		  									AND var = ? 
		  									AND gebi_nr = ? 
		  									AND ? BETWEEN maj_gueltig_ab AND maj_gueltig_bis 
		  									AND ? BETWEEN max_gueltig_ab AND max_gueltig_bis 
		  									AND ? BETWEEN mam_gueltig_ab AND mam_gueltig_bis
    						"""
 
   val sortenGosentxtForPrefLanguage = """
   select sorten_text, groessen_text 
from MA_VAR_DAT_ML
where 1=1
AND SPRACH_KZ = ?
AND art_nr = ?
AND var = ?
AND trunc(?) between gueltig_ab and gueltig_bis
    """ 
   
   val artDescForPrefLanguage  = """
     select art_bez from MA_WW_DAT_ML 
where 1=1
AND SPRACH_KZ = ?
AND art_nr = ?
AND trunc(?) between gueltig_ab and gueltig_bis
     """
   
  val uc4artQry = """  SELECT uc4_verp_art 
    									FROM ma_gebi_log_dat 
		  									WHERE art_nr = ? 
		  									AND gebi_nr = ? 
		 									AND ? BETWEEN gueltig_ab AND gueltig_bis
    						"""
   val distGlnQuery ="""select    
                a.lief_nr,     
                a.iln_nr ILN_LIEFERANT,    
                nvl(b.iln_nr, 0000000000000) DIST_GLN    
                from li_allg a,    
                li_lager b   
                where trunc(?) between a.gueltig_ab and a.gueltig_bis    
                and a.lief_nr = b.lief_nr    
                and a.lief_nr in (?)
                and b.lag_nr = 1   
                order by 1,2"""

  val subsysArtNoQry = """ 
     select ZB150K01.getSubsysNr(?, ?, ?, sysdate, ?) subsys_art_nr from dual  
    						"""
  def preOrderEDI(preOrderNumbers: String):String = {
    val preOrderEDIQry = """ SELECT DISTINCT stockOrder.BESTELL_NR,
						                    stockOrder.LAGER_LIEF_NR, 
						                    stockOrder.LIEF_NR, 
						                    trunc(stockOrder.LIEFER_DAT),
						                    pa.ART_NR,
						                    pa.VAR, 
						                    pa.GEBI_NR, 
						                    stockOrderArticle.BESTELL_MENGE,
						                    stockOrderArticle.EK_PREIS_EUR,
						                    0, 
						                    vl.HIER_LFD
						                 FROM
						                   ZB_PROJEKTARTIKEL_XD  pa,
						                   ZB_LIEF_BESTELLUNG stockOrderArticle, 
						                   ZB_BESTELLUNG stockOrder,
						                    zb_projekte_vl_xd  pvl,
						                    zb_vl vl 
						            		 WHERE
						                  stockOrder.tid = stockOrderArticle.tid
						                  AND pa.PROJEKTARTIKEL_XD_ID = stockOrderArticle.PROJEKTARTIKEL_XD_ID
						                  and stockOrder.projekt_vl_xd_id = pvl.projekt_vl_xd_id
						                  AND vl.vl_id               = pvl.vl_id
						                  AND stockOrderArticle.BESTELL_MENGE > 0
						                  AND stockOrder.BESTELL_STATUS != 'EXP' 
						                  AND stockOrder.BESTELL_NR IN (""" + preOrderNumbers + """)
						            		 ORDER BY stockOrder.BESTELL_NR
		  		"""
	preOrderEDIQry
  }

  //val charsetForCountry= """ select c02k01.C02P01_GET_PAR_C('BD','BD_COUNTRY' ) from dual """
  def getBBXD_DataQry(suppNrs: String): String = {
    val getBBXD_DataQry = """
   				select inn.bestell_nr , inn.lager_lief_nr ,inn.lief_nr , inn.liefer_dat, 
					inn.art_nr , inn.var , inn.gebi_nr ,sum(inn.akt_menge_1),
					inn.ek_preis_eur , inn.subsys_art_nr  from 
					 (select distinct zb.bestell_nr bestell_nr, zb.lager_lief_nr lager_lief_nr,zb.lief_nr lief_nr, trunc(zb.liefer_dat) liefer_dat, 
					proart.art_nr art_nr, proart.var var, proart.gebi_nr gebi_nr,
					zbv.akt_menge_1 akt_menge_1, 
					zlb.ek_preis_eur ek_preis_eur, zbv.subsys_art_nr subsys_art_nr,zbv.tid
					from
					 zb_bestellung zb,
					 zb_lief_bestellung zlb,
					 zb_bkz_verteilung zbv,
					 zb_projektartikel_xd proart
					 where zb.tid = zlb.tid
					 and zb.tid = zbv.tid_lief
					 and proart.projektartikel_xd_id = zbv.projektartikel_xd_id
					 and proart.projektartikel_xd_id = zlb.projektartikel_xd_id
					 and zb.bestell_typ = ?
					 and zb.erste_zweite_lief_kz = ?
					 and zb.bestell_status in(?, ?)
					 and zb.bestell_dat = trunc(?)
					 and zb.liefer_dat = trunc(?)
					 and zb.projekt_xd_id = ?
					 and zb.lief_nr in(""" + suppNrs + """)
					 and nvl(zbv.akt_menge_1 + zbv.akt_menge_2+zbv.akt_menge_3+zbv.akt_menge_4, 0) >0 ) inn
					   group by inn.bestell_nr, inn.lager_lief_nr ,inn.lief_nr , inn.liefer_dat, 
					inn.art_nr , inn.var , inn.gebi_nr ,
					inn.ek_preis_eur , inn.subsys_art_nr  
   					ORDER BY  inn.bestell_nr """
    getBBXD_DataQry
  }

  def getPAXD_BBXD_DataQry(suppNrs: String): String = {
    val getPAXD_BBXD_DataQry = """ select inn.bestell_nr , inn.lager_lief_nr ,inn.lief_nr , inn.liefer_dat, 
					inn.art_nr , inn.var , inn.gebi_nr ,sum(inn.akt_menge_1) ,
					inn.ek_preis_eur , inn.subsys_art_nr, inn.bbnnr, 0 from 
					 (select distinct zb.bestell_nr bestell_nr, zb.lager_lief_nr lager_lief_nr,zb.lief_nr lief_nr, trunc(zb.liefer_dat) liefer_dat, 
					proart.art_nr art_nr, proart.var var, proart.gebi_nr gebi_nr,
					zbv.akt_menge_1 akt_menge_1, 
					zlb.ek_preis_eur ek_preis_eur, zbv.subsys_art_nr subsys_art_nr,zbv.tid, NVL (st.bbnnr,0) bbnnr
					from
					 zb_bestellung zb,
					 zb_lief_bestellung zlb,
					 zb_bkz_verteilung zbv,
					 zb_projektartikel_xd proart,
					 zb_bestellung zb_store,
					 zb_rt_bkz2_view st
					  where 1=1
					 and trunc(sysdate) BETWEEN st.gueltig_ab AND st.gueltig_bis 
					  AND NVL(st.kz_schliessung,0) = 0 
					  AND NVL(st.kz_bkz_art,0) = 0 
					AND st.bkz != c02k01.C02P02_GET_PAR_N('ZB', 'SIEBEL_STORE',555 )
					 and zb.tid = zlb.tid
					 and zb.tid = zbv.tid_lief
					 and zb_store.bestell_typ = ?
					 and zb_store.tid = zbv.tid
					 and zb_store.hier_lfd = st.hier_lfd
					 and proart.projektartikel_xd_id = zbv.projektartikel_xd_id
					 and proart.projektartikel_xd_id = zlb.projektartikel_xd_id
					 and zb.bestell_typ = ?
					 and zb.erste_zweite_lief_kz = ?
					 and zb.bestell_status in(?, ?)
					 and zb.bestell_dat = trunc(?)
					 and zb.liefer_dat = trunc(?)
					 and zb.projekt_xd_id = ?
					 and zb.lief_nr in(""" + suppNrs + """)
					 and nvl(zbv.akt_menge_1 + zbv.akt_menge_2+zbv.akt_menge_3+zbv.akt_menge_4, 0) >0) inn
					   group by inn.bestell_nr, inn.lager_lief_nr ,inn.lief_nr , inn.liefer_dat, 
					inn.art_nr , inn.var , inn.gebi_nr ,
					inn.ek_preis_eur , inn.subsys_art_nr,inn.bbnnr
					 ORDER BY  inn.bestell_nr """
    getPAXD_BBXD_DataQry
  }
}//end of SCEDIGlue