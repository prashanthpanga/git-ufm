package net.metrosystems.ufm.orderinfo

import net.metrosystems.ufm.orderinfo.entity.OrderInfoFilterEntity
import java.util.regex.Pattern
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.util.UFMLogger.log
@serializable
class OrderInfoValidation(parent: OrderInfoScreen) {

   /**
   * To check whether the given filter criteria is valid or not
   */
  def isValidFilterCriteria(fltrEnty: OrderInfoFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    log.debug("Order Information screen filter validation started.")
    val adlFltrNumPattern = Pattern.compile("[<;>;%]?=?[\\d+\\;+\\,+\\' '?]+%?")
    if (fltrEnty.artNr != null && !fltrEnty.artNr.equalsIgnoreCase("") && adlFltrNumPattern.matcher(fltrEnty.artNr.toString()).matches() == false) {
      sb = new StringBuffer(parent.getKeyVal("pmArtCriteria"))
    } else if (fltrEnty.supplier != null && !fltrEnty.supplier.equalsIgnoreCase("") && adlFltrNumPattern.matcher(fltrEnty.supplier.trim()).matches() == false) {
      sb = new StringBuffer(parent.getKeyVal("pmSupCriteria"))
    }else if (fltrEnty.subArtNr != null && !fltrEnty.subArtNr.equalsIgnoreCase("") && adlFltrNumPattern.matcher(fltrEnty.subArtNr.toString()).matches() == false) {
      sb = new StringBuffer(parent.getKeyVal("pmArtCriteria"))
    }else if(fltrEnty.artNr ==null && fltrEnty.subArtNr ==null && fltrEnty.supplier ==null){
            sb = new StringBuffer(parent.getKeyVal("pmMandateOrderInfoCriteria"))
    }
      sb
  }
   def DisplayMsg = {
    log.debug("Order Information DisplayMsg triggered")
    if (parent.lbPMArtList.size > 1000) parent.showMsg("The query returns more than 1000 results. Please limit your choice using the filter function!", "info")
  }
  
}