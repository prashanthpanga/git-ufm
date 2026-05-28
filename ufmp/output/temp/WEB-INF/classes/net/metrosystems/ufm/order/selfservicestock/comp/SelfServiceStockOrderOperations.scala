package net.metrosystems.ufm.order.selfservicestock.comp

import org.apache.wicket.ajax.AjaxRequestTarget
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import java.text.NumberFormat
import net.metrosystems.base.web.RootApp
import java.text.SimpleDateFormat
/**
 * This class is a facade for self service stock orders business methods.
 *
 */
object SelfServiceStockOrderOperations {
  val PARAMETER_PURCHASE_AREA = "paramPUAR"

  val PARAMETER_SALES_LINE = "paramSL"

  val PARAMETER_STORE_ID = "paramSID"

  val PARAMETER_ORDER_DAY = "parameterOrderDay"
  val PARAM_MERCH_GRP="paramMerchGrp"

}
class SelfServiceStockOrderOperations (selfServiceStockOrderScreen: SelfServiceStockOrderScreen) extends Serializable {
  def doRelease(target:AjaxRequestTarget): Int = {
    var result = -1;
    val listToSave = selfServiceStockOrderScreen.listPanel._masterList.filter(!_.getChangeType().equals(StateChangeType.NONE))
    if(!listToSave.isEmpty) {
      val userID= selfServiceStockOrderScreen.rootSession.userId()
	  result = selfServiceStockOrderScreen.orderService.exportSelfServiceOrders(selfServiceStockOrderScreen.selfServiceStockOrderCriteria,listToSave,userID)
    }
    result
  }

  def doRefresh(target: AjaxRequestTarget) = {
    selfServiceStockOrderScreen.listPanel.masterList = selfServiceStockOrderScreen.loadMasterList(target)
    selfServiceStockOrderScreen.listPanel._masterList.clear()
    selfServiceStockOrderScreen.listPanel._masterList.++=:(selfServiceStockOrderScreen.listPanel.masterList.sortWith((a, b) => (a.art < b.art)))
    selfServiceStockOrderScreen.listPanel.currentArticleListPage = 0;
    selfServiceStockOrderScreen.listPanel.readOnly = false;
    selfServiceStockOrderScreen.listPanel.doInitialize
    target.add(selfServiceStockOrderScreen.listPanel)
  }
  def createExportData(selfServiceStockOrderScreen: SelfServiceStockOrderScreen) = {
    var orderList: List[SelfServiceStockOrderArticleEntity] = selfServiceStockOrderScreen.loadReportData
    val numFormater = NumberFormat.getInstance(RootApp.getDBLocale4Number)
    val liExport = new ListBuffer[Any]()

    liExport.clear()

    val lblsortGroup = "S/G"
    val lblarticleNumber = "Art-No"
    val lblvariantNumber = "Var-No"
    val lblgebiNo = "Bdle"
    val lblSubsys = "Subsys No."
    val lblArtDesc = "Description"
    val lblSortText = "SortText"
    val lblSizeText = "SizeText"
    val lblCbb = "CBB"
    val lblmoq = "MOQ"
    val lblorderFactor = "Order Factor"
    val lblPT = "PT"
    val lblDCNo = "DC Nr"
    val lbldcName = "DC Name"
    val lblorderedQuantity = "Order Qty"
    val lbldeliveryDay = "Delivery Day"
    val lblSON = "Sales Order Number"

    var sb = new StringBuffer("sep=;\n")
    val header = lblsortGroup + ";" + lblarticleNumber + ";" + lblvariantNumber + ";" + lblgebiNo + ";" + lblSubsys + ";" + lblArtDesc + ";" + lblSortText + ";" +
      lblSizeText + ";" + lblCbb + ";" + lblmoq + ";" + lblorderFactor + ";" + lblPT + ";" + lblDCNo + ";" + lbldcName + ";" + lblorderedQuantity + ";" + lbldeliveryDay + ";" + lblSON

    sb.append(header)
    sb.append("\n")
    val quotes = """""""
    orderList.foreach(ele => {
      liExport.append(quotes + ele.sortGroupNumber + quotes)
      liExport.append(quotes + ele.art + quotes)
      liExport.append(quotes + ele.variant + quotes)
      liExport.append(quotes + ele.gebi + quotes)
      liExport.append(quotes + ele.subSysNo + quotes)
      liExport.append(quotes + (if (ele.articleDescription != null) ele.articleDescription else "") + quotes)
      liExport.append(quotes + (if (ele.sortText != null) ele.sortText else "") + quotes)
      liExport.append(quotes + (if (ele.sizeText != null) ele.sizeText else "") + quotes)
      liExport.append(quotes + ele.cbb + quotes)
      liExport.append(quotes + ele.moq + quotes)
      liExport.append(quotes + (if (ele.ordFactor != null) ele.ordFactor else "") + quotes)
      liExport.append(quotes + (if (ele.ordFactor != null) {if (ele.ordFactor) "Yes" else "No"} else "No") + quotes)
      liExport.append(quotes + ele.dcNumber + quotes)
      liExport.append(quotes + ele.dcName + quotes)
      
      liExport.append(quotes + numFormater.format(ele.orderQuantity) + quotes)
      liExport.append(quotes + new SimpleDateFormat("dd.MM.yyyy").format(ele.stockDeliveryDay) + quotes)
      liExport.append(quotes + ele.salesOrderNumber + quotes)

      sb.append(liExport.mkString(";"))
      sb.append("\n")
      liExport.clear()

    })
    sb
  }

}