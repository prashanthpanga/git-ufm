package net.metrosystems.ufm.orderimport.process

import scala.io.Source
import net.metrosystems.base.web.RootApp
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.orderimport.entity.OIFilterEntity
import net.metrosystems.ufm.orderimport.entity.OIEntity
import net.metrosystems.base.util.UFMLogger.log
import scala.concurrent.duration.DurationInt
import akka.actor.Props
import akka.pattern.ask
import akka.util.Timeout
import net.metrosystems.ufm.orderimport.entity.OIEntity
import java.util.Date
import java.text.DecimalFormat
import java.text.NumberFormat
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.ufm.orderimport.entity.OICUDGlue
import net.metrosystems.ufm.orderimport.entity.OIReadGlue
import net.metrosystems.base.web.RootAppConstants
import java.sql.Connection
import net.metrosystems.ufm.orderimport.OIScreen
import net.metrosystems.ufm.orderimport.OIValidation
import net.metrosystems.ufm.orderimport.entity.OIFileUploadEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.util.UFMUtils

class OIFileProcessor(is: java.io.InputStream, filterEnty: OIFilterEntity, ms: OIScreen) {
  val blockSize = 10f
  var totalSize = 0; var noOfBlocks = 0

  /* Define number and date formats */
  val df = RootApp.dateFormat
  df.setLenient(false)   // UFM-280: FU (at least 4) - insufficient date validation
  val nf = NumberFormat.getNumberInstance(RootApp.getDBLocale4Number).asInstanceOf[DecimalFormat]
  nf.applyPattern("#,###,##0.00")
  val readGlue = new OIReadGlue(Some(filterEnty))
  val cudGlue = new OICUDGlue(Some(filterEnty))

  private[this] def getLines(): List[String] = {
    var lines: List[String] = List()
    try {
      (is != null) match {
        case true => {
          lines = Source.fromInputStream(is).getLines.toList

          totalSize = lines.size
          val rem = totalSize % blockSize
          if (rem > 0f) noOfBlocks = Math.ceil(totalSize / blockSize).toInt
          else noOfBlocks = Math.floor(totalSize / blockSize).toInt
        }

        case false => log.debug("File path is empty")
      }
    } catch {
      case e: Exception => log.debug("getLines process is failed:" ,e)
    }

    lines
  }

  private[this] def getSliceInfo(): ListBuffer[(Int, Int)] = {
    val liSliceInfo = ListBuffer[(Int, Int)]()
    var temp = 0; val bs = blockSize.intValue()
    for (i <- 0 to (noOfBlocks - 1)) {
      (i == 0) match {
        case true => {
          temp = bs
          if (totalSize <= temp) {
            liSliceInfo.append((i, (totalSize - 1)))
            log.debug(" a. slice " + (i) + ":" + (totalSize - 1))
          } else {

            liSliceInfo.append((i, (temp - 1)))
            log.debug(" b. slice " + i + ":" + (temp - 1))
          }
        }
        case false => {
          temp = (i * bs)
          if (totalSize <= (temp + bs)) {
            liSliceInfo.append((temp, (totalSize - 1)))
            log.debug(" c. slice " + temp + ":::" + (totalSize - 1))
          } else {
            liSliceInfo.append((temp, (temp + bs - 1)))
            log.debug(" d. slice " + temp + "::" + (temp + bs - 1))
          }
        }
      }

    }
    liSliceInfo
  }

  def startFileProcess(fileUploadEnty:OIFileUploadEntity) = {
     var execId:Long  = 0
    try {
      (is != null) match {
        case true => {
          execId = readGlue.getExecId()
          log.info("The exection identifier:[" + execId + "] for processing the file:" + fileUploadEnty.fileName + "*****")
        filterEnty.osDelDayCheck=  fileUploadEnty.osDelDayCheck
        filterEnty.priceCheck=  fileUploadEnty.priceCheck

          val insFileStatus = cudGlue.insFileLoandInfo(execId,fileUploadEnty.fileName,fileUploadEnty.loggedInUserID)
          insFileStatus match {
            case 0 => {
              doFileProcess(execId, getIOEntities(getLines()), getSliceInfo(), fileUploadEnty.loggedInUserID)
            }

            case x => log.error("File insert operation is failed with error code:" + x)
          }
        }
        case _ => log.debug("The input file streem is empty/null")
      }
    } catch {
      case e: Exception =>{ log.error("Input file processing is failed:" ,e)
        cudGlue.updFileLoadStatus(execId, RootAppConstants.STATUS_TERMINATE)
        throw e
      }
    }
  }

  private[this] def doFileProcess(execId: Long, liInput: ListBuffer[OIEntity], liSliceInput: ListBuffer[(Int, Int)], userId: String) = {
    implicit val timeout = Timeout(2000.second)
    implicit val ec = RootApp.system.dispatcher

    printInfo(liInput, liSliceInput)

    val validate = new OIValidation(ms); validate.setFilterEntity(Some(filterEnty))
    val finalResult = new ListBuffer[OIEntity]()
    val f = RootApp.oiGuard ? OIProcessInput(liInput, liSliceInput, validate)
    f.onSuccess {
      case result: OIProcessResult => {
        var isSuccess = false
        try {
          finalResult.appendAll(result.liResult)
          val liDataArts = finalResult.filter(_.liErrorCode.isEmpty).
            groupBy(ele => (ele.processType, ele.art, ele.variant, ele.gebi, ele.hier_lfd, ele.delDay, ele.dcNr, ele.suppNo)).map(_._2.head).to[ListBuffer]
          val liErrArts = finalResult.filter(_.liErrorCode.nonEmpty)
          isSuccess = if (liErrArts.nonEmpty) false else true
          
          val dsdCheck = !liDataArts.filter { ele => ele.processType==5 && ele.osCalDate == null }.isEmpty
          val stocCheck = !liDataArts.filter { ele => ele.processType==1}.isEmpty
          val stocDist = !liDataArts.filter { ele =>(ele.processType==2 || ele.processType==3)}.isEmpty  
          val stocOrderCorrCheck = !liDataArts.filter { ele => ele.processType==70}.isEmpty
          val supplierMoqCheck = !liDataArts.filter { ele => ele.processType==71}.isEmpty
          val stocCheckwithRemarks = !liDataArts.filter { ele => ele.processType==81}.isEmpty
          val familyupload = !liDataArts.filter { ele => ele.processType==77}.isEmpty
          
      def getCheck={
     if ((!filterEnty.osDelDayCheck) || (stocCheck) || (stocCheckwithRemarks) || (stocDist))false else {
       
      if((liDataArts.filter { ele =>(ele.processType==4 || ele.processType==5)}.length== liDataArts.filter { ele => DateUtil.isSameDay(ele.delDay, ele.osCalDate)}.length) 
          || dsdCheck){  
          false
      }
      else true   
     }
      }
      
val flag = ((liDataArts.exists { ele => ele.ProposedDate != null} )||getCheck|| (liDataArts.exists { ele => (ele.dcHolidayDate != null && ele.processType==1)}))

          liDataArts.foreach(enty => {
            log.debug("Final entity::" + enty.avg + " ****************************" + " SIZE:" + enty.liErrorCode.size + " LEN:" + enty.liErrorCode.length)
            enty.liErrorCode.foreach(ec => {
              log.debug("      DATA     ECode:-->" + ec + "<--")
            })
            log.debug("Final entity::" + enty.avg + " ----------------------------")
          })

          liErrArts.foreach(enty => {
            log.debug("Final entity::" + enty.avg + " ****************************" + " SIZE:" + enty.liErrorCode.size + " LEN:" + enty.liErrorCode.length)
            enty.liErrorCode.foreach(ec => {
              log.debug("      ERROR     ECode:-->" + ec + "<--")
            })
            log.debug("Final entity::" + enty.avg + " ----------------------------")
          })

          log.info("The exection identifier:[" + execId + "] for processing the file:" + filterEnty.fileName + "*****")
          //insDataInfo(execId, lbOIEnt, con)
          //insDateChangeDataInfo
          (liErrArts.size > 0) match {
            case true => {
              log.info("Number of error articles:" + liErrArts.size)
              val insErrStatus = cudGlue.insErrInfo(execId, liErrArts)
              insErrStatus match { case 0 => log.info("Insert error articles operation is success"); case x => log.error("Insert error articles operation is failed with error code:" + x) }
            }
            case _ => log.info("No error records found")
          }

          if (!flag) {
            (liDataArts.size > 0) match {
              case true => {
                val processStatus = cudGlue.processQtyDist(execId, liDataArts, ms.MoqPermap)
                processStatus match {
                  case 0 => {
                    log.info("Process articles operation is success")
                  }

                  case x => {
                    log.error("Process articles operation is failed with error code:" + x)
                    if (isSuccess) isSuccess = false
                  }
                }
              }

              case false => log.info("No data records found")
            }
          } else {

            (liDataArts.size > 0) match {
              case true => {
                log.info("Number of error articles:" + liDataArts.size)
                val insDatStatus = cudGlue.insDateChangeDataInfo(execId, liDataArts, filterEnty)
                insDatStatus match { case 0 => log.info("Insert date change articles operation is success"); case x => log.error("Insert date change articles operation is failed with error code:" + x) }
              }
              case _ => log.info("No date change records found")
            }
          }

          if (liErrArts.nonEmpty) {
            cudGlue.updFileLoadStatus(execId, RootAppConstants.STATUS_ERR)
          } else if (!isSuccess) cudGlue.updFileLoadStatus(execId, RootAppConstants.STATUS_TERMINATE)
          else if (flag) cudGlue.updFileLoadStatus(execId, RootAppConstants.STATUS_WAIT)
          else cudGlue.updFileLoadStatus(execId, RootAppConstants.STATUS_DONE)

        } catch {
          case e: Exception => {
            log.error("Error occurred while processing the file:", e)
            cudGlue.updFileLoadStatus(execId, RootAppConstants.STATUS_TERMINATE)
          }
        } finally {}
      }
    }

    f.onFailure {
      case e => log.error("An error has occured while processing the importfile: ", e)
    }
  }

  private[this] def getIOEntities(liLineString: List[String]): ListBuffer[OIEntity] = {
    val lbIOE = ListBuffer[OIEntity]()
    val list = ListBuffer(0,1,2,3,4,5,6,70,71,81,90,77)
    try {
    liLineString.drop(6).foreach(ele => {
      val av = ele.split(";")
      var qty=0f
      var delDaySt:java.util.Date = null
      (av.nonEmpty) match {
        case true => {
          val lb = ListBuffer[String](); lb.append("24")

          if(av(0)== "70" || av(0) == "71"){
            qty = av(5).toFloat
          }
          else{
            if(av(0)!="77" && (list.contains(av(0).toInt))){
            qty = if(UFMUtils.checkIfOrderQty(av(5))) nf.parse(av(5).trim).floatValue() else 0f
            }
          }
          if(av(0)!="77" && (list.contains(av(0).toInt))){
           delDaySt = if(UFMUtils.checkIfDate(av(6)))df.parse(av(6).trim) else null
          }
          
        
          var supp:Option[Int] = None
          supp = (av.size >= 8) match {
            case true => (if (av(7) != null && av(7).trim.nonEmpty) Some(av(7).toInt) else None)
            case _    => None
          }
           var dcNr = -1
          dcNr = (av.size >= 9) match {
            case true => (if (av(8) != null && av(8).trim.nonEmpty) av(8).toInt else -1)
            case _    => -1
          }
           var price = 0f
          price = (av.size >= 10) match {
            case true => (if (av(9) != null && av(9).trim.nonEmpty) av(9).toFloat else 0f)
            case _    => 0f
          }
           var remarks = ""
           if(av(0)== "81"){
             remarks = av(10).toString
           }
           if(av(0)== "77" && av.size>=5){
               remarks = av(10).toString
             }
           if(av(0)=="77" && av.size==4){
             remarks = ""
           }
           
           
            var store = 0
          store = (av.size >= 5) match {
            case true => (if (av(4) != null && av(4).trim.nonEmpty) av(4).toInt else 0)
            case _    => 0
          }
            if(av(0)=="77"){
              var VG = cudGlue.getVG(av(1).toInt)
              VG.foreach{ele=>{
                av(2)=ele._1.toString
                av(3)=ele._2.toString
                val oie = OIEntity(filterEnty.puar, filterEnty.fileName, filterEnty.loadedDate,
              av(1).toInt, av(2).toInt, av(3).toInt,
              store, qty, supp, delDaySt,remarks, STATUS_OPE, -1, filterEnty.loggedInUserID)
              oie.processType = (av(0).toInt)
              oie.dcNr = (dcNr)
              oie.ordPrice= (price)

              lbIOE.append(oie)
              }}
              if(VG.isEmpty){
                val oie = OIEntity(filterEnty.puar, filterEnty.fileName, filterEnty.loadedDate,
            av(1).toInt, av(2).toInt, av(3).toInt,
            store, qty, supp, delDaySt,remarks, STATUS_OPE, -1, filterEnty.loggedInUserID)
            oie.processType = (av(0).toInt)
            oie.dcNr = (dcNr)
            oie.ordPrice= (price)

          lbIOE.append(oie)
              }
            }
          if(av(0)!="77"){
          val oie = OIEntity(filterEnty.puar, filterEnty.fileName, filterEnty.loadedDate,
            av(1).toInt, av(2).toInt, av(3).toInt,
            store, qty, supp, delDaySt,remarks, STATUS_OPE, -1, filterEnty.loggedInUserID)
            oie.processType = (av(0).toInt)
            oie.dcNr = (dcNr)
            oie.ordPrice= (price)

          lbIOE.append(oie)
          }
        }

        case false => /* Do nothing */
      }
    })
    }catch {
      case e: Exception => {log.error("Input file processing is failed:" ,e); throw e}
    }

    lbIOE
  }

  /**
   * art;var;gebi;sid;qty;deliveryDayStore;supplier
   * var puar: Int,
   * var fileName: String,
   * var loadedDate:Date,
   * var art: Int,
   * var variant: Int,
   * var gebi: Int,
   * var sid : Int,
   * var ordQty:Float,
   *
   * var suppNo:Int,
   * var delDay:Date,
   *
   * var status:String = "",
   * var execId:Long= -1l,
   * var createdBy:String = "-1",
   * var hier_lfd: Int    = -1,
   * var liErrorCode:ListBuffer[String] = ListBuffer()
   */

  def printInfo(liInput: ListBuffer[OIEntity], liSliceInput: ListBuffer[(Int, Int)]) = {

    log.debug(" total no of elements:" + liInput.size + " articles:" + liInput.map(_.art))

    log.debug("******************* Slice Info Start *******************")
    liSliceInput.foreach(slice => {
      log.debug(slice._1 + " <--> " + slice._2)
    })
    log.debug("******************* Slice Info End *******************")
  }
} 