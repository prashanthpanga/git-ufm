package net.metrosystems.ufm.autoexport

import net.metrosystems.base.util.UFMLogger.log
import java.util.Date
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.masterdata.AssortmentEntity
import java.sql.PreparedStatement
import net.metrosystems.base.web.RootApp
import java.sql.SQLException
import net.metrosystems.base.web.RootAppConstants
@serializable
class AutoExport() {

  //val rootSession = getSession().asInstanceOf[RootSession]
  val intervalDurationMillis = 300000
  var export = null

  /**Trigger the auto export job for every interval of time*/
  def startAutoExport() {
    try {
      log.info("AutoExport Job triggred at " + DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)))
      //log.info("AUTO EXPORT getAutoExportDetails started at " +  DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date())))
      val dsdExportOrders = getAutoExportGlue.getDsdOrders4Exp()
      val cotReachedDSDEntities = dsdExportOrders.filter(ele => isCotTimeReached4xportDSD(ele._6))
      cotReachedDSDEntities.foreach {
        ele => 
          {
            val count= getAutoExportGlue.UpdateAutoExpDSDStatus(ele._3,ele._1,ele._2,ele._4)
           if(count>0) getAutoExpDSD().doExportDSDProject(ele._3, ele._1, ele._5, ele._2, ele._4)
          }
      }

      val allExportProjList = getAutoExportGlue.getAutoExportDetails()
      //log.info("AUTO EXPORT getAutoExportDetails END at " +  DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date())))
      val cotReachedEntites = allExportProjList.filter(ele => isCotTimeReached4xport(ele))
      val cutoffReachedProjs = cotReachedEntites.groupBy(_.cutOff)
      cutoffReachedProjs.foreach(ele => {
          val projsToUpdate = ele._2.map(_.proId).distinct.mkString(",")
          log.info("Projects cot reached for cutoff time:"+ ele._2.head.cutOff +" ---->" + projsToUpdate)
          RootApp.glue.UpdateAutoExpReleaseStatusTo2(projsToUpdate, ele._2.head.cutOff, 2)
      })
      cotReachedEntites.foreach(ele => {
        //if (RootApp.glue.projStatusCheck(ele.proId, ele.cutOff)._1) RootApp.glue.UpdateAutoExpReleaseStatus(ele.proId, ele.cutOff, 2)
        log.info("AUTO EXPORT getAutoExpEntites4Project started at " + DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date())) + " Project " + ele.proId)
        ele.isBBXD match {
          case true => {
            getAutoExportGlue.getAutoExpEntites4Project(ele).foreach(ele => {

              getAutoExpBBXD.doExportBBXDProject(ele)
            })
          }
          case false => {
		    if(ele.pushThrough)
            {
              getAutoExportGlue.setDelDayDc4BBXDPro(ele)
               if (getAutoExportGlue.chkSTASProEligible4EXP(ele.ordDate, ele.delDate, ele.cutOff, ele.proId.toInt) && !getAutoExportGlue.chkExpStatus(ele.ordDate, ele.delDate, ele.cutOff.toString(), ele.proId.toInt,12)) getAutoExpSTAS.autoExportCentralStock(ele)
              else {
                if (!RootApp.glue.projStatusCheck(ele.proId, ele.cutOff)._2) RootApp.glue.UpdateAutoExpReleaseStatus(ele.proId, ele.cutOff, 5)
                val mesg=" Project ID" +ele.proId+"order date"+ele.ordDate+" and Delivery date"+ele.delDate+"for cotoff time"+ele.cutOff+"is already exported"
                exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_AUTOEXPORT, mesg, RootAppConstants.PRIORITY_INFO, null)
                log.info("AUTO_EXPORT For Push the project:" + ele.proId + " for order day:" + ele.ordDate + " and Del Day:" + ele.delDate + "and cutoff time:" + ele.cutOff
                  + "  already exported or order quantites are not maintained")
              }
              
            }else {
		       getAutoExportGlue.setDelDayDc4BBXDPro(ele)
		        if (getAutoExportGlue.chkSTASProEligible4EXP(ele.ordDate, ele.delDate, ele.cutOff, ele.proId.toInt) && !getAutoExportGlue.chkExpStatus(ele.ordDate, ele.delDate, ele.cutOff.toString(), ele.proId.toInt,12)) getAutoExpSTAS.autoExportCentralStock(ele)
              else {
                if (!RootApp.glue.projStatusCheck(ele.proId, ele.cutOff)._2) RootApp.glue.UpdateAutoExpReleaseStatus(ele.proId, ele.cutOff, 5)
                val mesg=" Project ID" +ele.proId+"order date"+ele.ordDate+" and Delivery date"+ele.delDate+"for cotoff time"+ele.cutOff+"is already exported"
                exportGlue.writeInMesgTable(RootAppConstants.MESSAGE_TYPE_AUTOEXPORT, mesg, RootAppConstants.PRIORITY_INFO, null)
                log.info("AUTO_EXPORT the project:" + ele.proId + " for order day:" + ele.ordDate + " and Del Day:" + ele.delDate + "and cutoff time:" + ele.cutOff
                  + "  already exported or order quantites are not maintained")
              }
             }
          }
          }
        log.info("AUTO EXPORT getAutoExpEntites4Project ENDED at " + DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date())) + " Project " + ele.proId)

      })
    } catch {
      case e: Exception => log.error("Cycle of assortment thread was failed ", e)
    }
  }

  var exportGlue: AutoExportGlue = null
  def getAutoExportGlue(): AutoExportGlue = {
    if (exportGlue == null) exportGlue = new AutoExportGlue()
    exportGlue
  }

  var autoExpBBXD: AutoExportBBXD = null
  def getAutoExpBBXD(): AutoExportBBXD = {
    if (autoExpBBXD == null) autoExpBBXD = new AutoExportBBXD()
    autoExpBBXD
  }
  var autoExpSTAS: AutoExportSTAS = null
  def getAutoExpSTAS(): AutoExportSTAS = {
    if (autoExpSTAS == null) autoExpSTAS = new AutoExportSTAS()
    autoExpSTAS
  }
  var autoExpDSD: AutoExportDSD = null
  def getAutoExpDSD(): AutoExportDSD = {
    if (autoExpDSD == null) autoExpDSD = new AutoExportDSD()
    autoExpDSD
  }

  /* convert string into int without this(: of HH:mm) */
  def StringHHmmToIntHHmm(hhmm: String): Int = {
    val time = Integer.parseInt(hhmm.replace(":", "").substring(0, 4)) // convert string into int without this(: of HH:mm) 
    time
  }


  def isCotTimeReached4xportDSD(ele: String): Boolean = {
    var cotCheck = false
    // StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime-0)).substring(0,5)) >= StringHHmmToIntHHmm(ele.cot) && StringHHmmToIntHHmm(ele.cot) >= StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime-intervalDurationMillis)).substring(0,5))
    if (!(ele == null) && !ele.isEmpty()) {
      cotCheck = StringHHmmToIntHHmm(DateUtil.getLocalDateTimeAutoExport(DateUtil.dateTimewithSecsFormatAutoExport.format(new Date().getTime - 0)).substring(0, 5)) >= StringHHmmToIntHHmm(ele)
    }
    cotCheck

  }
  def isCotTimeReached4xport(ele: AutoExportEntity): Boolean = {
    var cotCheck = false
    // StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime-0)).substring(0,5)) >= StringHHmmToIntHHmm(ele.cot) && StringHHmmToIntHHmm(ele.cot) >= StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime-intervalDurationMillis)).substring(0,5))
    if (!(ele.cot == null) && !ele.cot.isEmpty()) {
      cotCheck = StringHHmmToIntHHmm(DateUtil.getLocalDateTimeAutoExport(DateUtil.dateTimewithSecsFormatAutoExport.format(new Date().getTime - 0)).substring(0, 5)) >= StringHHmmToIntHHmm(ele.cot) && ele.AutoExport_flagStatus == 1

    }
    cotCheck
  }
}