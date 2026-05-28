package net.metrosystems.ufm.common.util.storeadlinfo.comp

import java.lang.Override
import java.util.Date
import scala.annotation.serializable
import scala.collection.JavaConversions.{ bufferAsJavaList, seqAsJavaList }
import scala.collection.mutable.ListBuffer
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.label.{ MSCurrencyLabel, MSLabel }
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import net.metrosystems.ufm.common.util.storeadlinfo.entity.{PromotionInfoGlue, StoreAdlInfoEntity, StoreAdlParamEntity}

class StoreAdlInfoPanel(id: String, modal: MSModalWindow) extends Panel(id) {
  setOutputMarkupId(true)

  val promoInfoGlue = new PromotionInfoGlue
  var artNoVal = "-"
  var variantVal = "-"
  var bdlVal = "-"
  var descVal = "-"
  var dcVal = "-"
  var sidVal = "-"

  val promoInfo: ListBuffer[StoreAdlInfoEntity] = new ListBuffer[StoreAdlInfoEntity]()
  val promoWMC = new WebMarkupContainer("promoWMC")
  val promoLdv = new ListDataProvider[StoreAdlInfoEntity](promoInfo)
  val promoView = new DataView[StoreAdlInfoEntity]("promoView", promoLdv) {
    @Override
    def populateItem(item: Item[StoreAdlInfoEntity]) {
      var promoEntity: StoreAdlInfoEntity = item.getModelObject
      item.setOutputMarkupId(true)

      val wmc2 = new RowWMC("wmc2", item)
      item.add(wmc2)
      if (promoEntity.promoId != 0) {
        wmc2.add(new MSLabel("promoIdVal", VarModel(promoEntity.promoId.toString)))
      } else {
        wmc2.add(new MSLabel("promoIdVal", VarModel("-")))
      }

      wmc2.add(new MSCurrencyLabel("salesPriceVal", VarModel(promoEntity.salesPrice)))
      if (promoEntity.promoPrice != 0) {
        wmc2.add(new MSCurrencyLabel("promoPriceVal", VarModel(promoEntity.promoPrice)))
      } else {
        wmc2.add(new MSLabel("promoPriceVal", VarModel("-")))
      }
    }
  }
  promoView setOutputMarkupId (true)
  promoWMC setOutputMarkupId (true)
  promoWMC add promoView

  val artNoValLabel = new MSLabel("artNoVal", VarModel(artNoVal))
  val variantValLabel = new MSLabel("variantVal", VarModel(variantVal))
  val bdlValLabel = new MSLabel("bdlVal", VarModel(bdlVal))
  val descValLabel = new MSLabel("descVal", VarModel(descVal))
  val dcValLabel = new MSLabel("dcVal", VarModel(dcVal))
  val sidValLabel = new MSLabel("sidVal", VarModel(sidVal))

  val commentInfo: ListBuffer[StoreAdlInfoEntity] = new ListBuffer[StoreAdlInfoEntity]()
  val commentLdv = new ListDataProvider[StoreAdlInfoEntity](commentInfo)

  val commentView = new DataView[StoreAdlInfoEntity]("commentView", commentLdv) {
    @Override
    def populateItem(item: Item[StoreAdlInfoEntity]) {
      val commentWMC2 = new RowWMC("commentWMC2", item)
      item.add(commentWMC2)
      val comEntity: StoreAdlInfoEntity = item.getModelObject
      item setOutputMarkupId true
      commentWMC2.add(new MSLabel("commentVal", VarModel(comEntity.comment)))
    }
  }

  val commentWMC = new WebMarkupContainer("commentWMC")
  commentWMC.setOutputMarkupId(true)
  commentWMC.setVisible(true)

  artNoValLabel setOutputMarkupId (true)
  variantValLabel setOutputMarkupId (true)
  bdlValLabel setOutputMarkupId (true)
  descValLabel setOutputMarkupId (true)
  dcValLabel setOutputMarkupId (true)
  sidValLabel setOutputMarkupId (true)

  this add artNoValLabel
  this add variantValLabel
  this add bdlValLabel
  this add descValLabel
  this add dcValLabel
  this add sidValLabel
  commentWMC add commentView
  this add commentWMC
  this add promoWMC

  def loadAdditionalInfo(isPromoInfo: Boolean, stParams: StoreAdlParamEntity, delDay: Date) {
    descVal = stParams.artDesc.toString()
    dcVal = stParams.dcNo.toString()
    sidVal = stParams.storeId.toString()
    artNoVal   = "" + stParams.avg.artNo; variantVal = "" + stParams.avg.varNo; bdlVal     = "" + stParams.avg.gebNo
 
    commentInfo.clear
    commentInfo.addAll(promoInfoGlue.loadComment(stParams.avg, new java.sql.Date(delDay.getTime), stParams.storeId))
    if (commentInfo.isEmpty) commentInfo.add(new StoreAdlInfoEntity("-", -1, -1f, -1f))

    promoInfo.clear
    (isPromoInfo) match {
      case true  => { promoInfo.addAll(promoInfoGlue.loadAllPrices(stParams.avg, new java.sql.Date(delDay.getTime), stParams.storeId)) }
      case false => { promoInfo.addAll(promoInfoGlue.loadSalesPrices(stParams.avg, new java.sql.Date(delDay.getTime), stParams.storeId)) }
    }
  }

  def onAbort = (target: AjaxRequestTarget) => {
    target.add(getPage())
    modal.close(target)
  }

  modal.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
      target.add(getPage())
      true
    }
  })
}