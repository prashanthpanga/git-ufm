package net.metrosystems.ufm.reportsUI
import net.metrosystems.ufm.reportsUI.entity.ReportsSelectedEntity
import net.metrosystems.ufm.common.util.UFMUtils
import org.apache.wicket.Component
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil

/**
 * Validations for reports UI screen
 */
@serializable
class ReportsValidation(parent: ReportsScreen) {

  val df = RootApp.dateFormat
  
  /**
   * To check and validate reports UI selected criteria 
   * (Component is used to set the focus on the component that has error)
   */
  
  def validateCriteria(fltrEnty: ReportsSelectedEntity): (StringBuffer,Component) = {
    var sb: StringBuffer = null
    if (fltrEnty.puar == 0 || fltrEnty.puar.toString.equals(""))
      return (new StringBuffer(parent.getKeyVal("reqPuar")), parent.rptPanel.puar)
    else if (fltrEnty.ordDayFrm == null || fltrEnty.ordDayFrm.toString().equals(""))
      return (new StringBuffer(parent.getKeyVal("reqOrdDateFrm")),parent.rptPanel.ordDayFrm)
    else if (fltrEnty.ordDayTill != null && fltrEnty.ordDayTill.compareTo(fltrEnty.ordDayFrm) < 0)
      return (new StringBuffer(parent.getKeyVal("invalidOrdDateTill")),parent.rptPanel.ordDayTill)
    else if (fltrEnty.delDayFrm != null && fltrEnty.delDayFrm.compareTo(DateUtil.formatCurrDate(fltrEnty.ordDayFrm)) < 0)
      return (new StringBuffer(parent.getKeyVal("invalidDelDateFrm")),parent.rptPanel.delDayFrm)
    else if (fltrEnty.delDayTill != null  && fltrEnty.delDayTill.compareTo(DateUtil.formatCurrDate(fltrEnty.ordDayFrm)) < 0)
      return (new StringBuffer(parent.getKeyVal("invalidDelDateTillOrd")),parent.rptPanel.delDayTill)
    else if (fltrEnty.delDayFrm != null && fltrEnty.delDayTill != null && fltrEnty.delDayTill.compareTo(fltrEnty.delDayFrm) < 0)
      return (new StringBuffer(parent.getKeyVal("invalidDelDateTill")),parent.rptPanel.delDayTill)
    else if (fltrEnty.suplrNos != null && !fltrEnty.suplrNos.trim().equals("")) {
      val suplrNosArray = fltrEnty.suplrNos.split("[ ,;]+")
      suplrNosArray.foreach(suplrNo => {
        if (!UFMUtils.checkIfNumber(suplrNo))
          return (new StringBuffer(parent.getKeyVal("invalidsuplrNos")),parent.rptPanel.suplrNos)
      })
    } else if (fltrEnty.artNos != null && !fltrEnty.artNos.trim().equals("")) {
      val artNosArray = fltrEnty.artNos.split("[ ,;]+")
      artNosArray.foreach(artNo => {
        if (!UFMUtils.checkIfNumber(artNo))
          return (new StringBuffer(parent.getKeyVal("invalidArtNos")),parent.rptPanel.artNos)
      })
    } else if (fltrEnty.stores != null && !fltrEnty.stores.trim().equals("")) {
      val storesArray = fltrEnty.stores.split("[ ,;]+")
      storesArray.foreach(store => {
        if (!UFMUtils.checkIfNumber(store))
          return (new StringBuffer(parent.getKeyVal("invalidstores")),parent.rptPanel.stores)
      })
    }
    (sb,null)
  }

}