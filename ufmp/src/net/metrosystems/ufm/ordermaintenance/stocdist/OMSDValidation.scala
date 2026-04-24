package net.metrosystems.ufm.ordermaintenance.stocdist
import scala.collection.mutable.ListBuffer

import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.RootAppConstants._
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.ordermaintenance.entity.OMFilterEntity
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDArticleEntity
import net.metrosystems.ufm.ordermaintenance.OMScreen

/**
 *  A util class which holds all the validations related to Order Maintenance stock distribution.
 */

@serializable
class OMSDValidation(ms: OMScreen) {

  /**
   * To get the updated mode STATUS_QU_UPD/UPDATE_MODE_OM , based on the given list of orders
   * Note:- STATUS_PRE_DEL or STATUS_ADD will be considered as UPDATE_MODE_OM
   * If non of the modes are exists it will return empty string ("").
   */
  def getUpdateMode(omArtEntyLi: ListBuffer[OMSDArticleEntity]): String = {
    var mode: String = ""
    val changeTypeOption = omArtEntyLi.filter(_.isExportReq()).headOption
    mode = changeTypeOption match {
      case Some(x) =>  UPDATE_MODE_QUANTITY
      case  _      => {
        /*if(omArtEntyLi.filter(ele => lbStatus.contains(ele.distUpdStatus)).headOption != None) UPDATE_MODE_QUANTITY 
        else ""*/
        ""
      }
    }    		
        		
    mode
  }//end of getUpdateMode

  /**
   * Prepare the required orders  for the supplier communication screen
   */
  def prepareOrders(artEntLi: ListBuffer[OMSDArticleEntity], selFLEnty: Option[OMFilterEntity]): ListBuffer[String] = {
    artEntLi.foreach(art => {
      log.debug("    art no:" + art.avg + " --> " + art.changeType + "  order No:" + art.ordNo)
      log.debug("                                                               ")
    })

    val dtFmt = RootApp.dateFormat
    val liResult = new ListBuffer[String]
    val head = new StringBuffer()
    val orders = new StringBuffer()

    /* 
     * Prepare the orders for the multiple DC's.
     * If more than one dc exists set the dc parameter as blank
     * other wise set the dc number  as parameter.
     */
    head.append(selFLEnty.get.puar).append(",")
    head.append(RootApp.vl_HierLfd).append(",")
    head.append(RootApp.vl).append(",")
    head.append(selFLEnty.get.dcNo).append(",")
    if (selFLEnty.get.ordDay != null)
      head.append(dtFmt.format(selFLEnty.get.ordDay)).append(",")
    else head.append("EMPTY").append(",")

    if (selFLEnty.get.delDayFrom != null)
      head.append(dtFmt.format(selFLEnty.get.delDayFrom)).append(",")
    else head.append("EMPTY").append(",")

    if (selFLEnty.get.delDayUntil != null)
      head.append(dtFmt.format(selFLEnty.get.delDayUntil)).append(",")
    else head.append("EMPTY").append(",")

    if (selFLEnty.get.ordType != null)
      head.append(selFLEnty.get.ordType).append(",")
    else head.append("EMPTY").append(",")
    // only distinct article order no's have return by this method
    artEntLi.distinct.foreach(artEle => {
      orders.append(artEle.ordNo).append(",")
    })

    /* deleting last character "," from the 	orders StringBuffer */
    if (orders != null && orders.length() > 0) { orders.deleteCharAt(orders.lastIndexOf(",")) }
    liResult.append(head.toString())
    liResult.append(orders.toString())

    liResult
  } // end of prepareOrders  

  /**
   * If any article is in change the state change is not none 
   */
  def isValidOperation(omOrdEntyLi: ListBuffer[OMSDArticleEntity]): Boolean = {
    val isRequired = if (omOrdEntyLi.filter(_.changeType != StateChangeType.NONE).size > 0) true else false
    isRequired
  } //end of isValidOperation

}