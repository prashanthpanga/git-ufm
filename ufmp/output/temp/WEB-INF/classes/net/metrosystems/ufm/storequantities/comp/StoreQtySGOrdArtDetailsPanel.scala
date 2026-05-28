package net.metrosystems.ufm.storequantities.comp
import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap, LinkedHashMap }
import scala.math.round
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{ DataView, ListDataProvider }
import org.apache.wicket.model.{ IModel, Model }
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.behavior.{ TableClickSelectionBehavior, TableHighlightBehavior, setTabFocusOnLoad }
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.wmc.AssortWMC
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.storequantities.StoreQtyScreen
import net.metrosystems.ufm.storequantities.entity.StoreQtyArticleEntity
import net.metrosystems.ufm.storequantities.entity.SQSGSalesInfoEntity
import net.metrosystems.ufm.storequantities.entity.SQSalesInfoEntity
import net.metrosystems.ufm.storequantities.entity.SQOpenOrderArticleEntity
import net.metrosystems.ufm.storequantities.entity.SQMoveHistoryEntity
import net.metrosystems.ufm.storequantities.entity.SQAdlOrderInfoEntity
import net.metrosystems.ufm.common.util.ArticlePromotionEntity
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.util.StateChangeType
import scala.math.Ordering.Implicits._
import org.apache.wicket.ajax.AbstractDefaultAjaxBehavior
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.JavaConversions.bufferAsJavaList
import net.metrosystems
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.ufm.suppliercommunication.entity.common.FormaterUtil
import net.metrosystems.base.web.RootApp
class StoreQtySGOrdArtDetailsPanel(model: ModalWindow, id: String, var _masterList: ListBuffer[SQOpenOrderArticleEntity]) extends Panel(id) {

  var qtytabIndex = 0
  var commnetTabIndex = (_masterList.size * 2) + 2

  val session = getSession().asInstanceOf[RootSession]
  var currArtListPage = 1
  /** Size of the page in page navigator for article list data view */
  var pageSize = 20
  val storeQtySGOrdArtForm = new Form("sgordartform")
  add(storeQtySGOrdArtForm)
  storeQtySGOrdArtForm.setOutputMarkupId(true)

  val sgOrdArtInfowmc = new WebMarkupContainer("sgordartmainwmc")
  sgOrdArtInfowmc.setOutputMarkupId(true)
  storeQtySGOrdArtForm.add(sgOrdArtInfowmc)

  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]()

  var ldv1 = new ListDataProvider[SQOpenOrderArticleEntity](_masterList.sortBy(ele => (ele.artNr,ele.varNr,ele.gebiNr,ele.deliveryDate)))
/** start of SG level open order list table*/
  var ordArtDataView = new DataView[SQOpenOrderArticleEntity]("sgordarttable", ldv1) {
    val serialVersionUID = 1L
    // add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[SQOpenOrderArticleEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } // end of page size change check.
      val storeSgOrdArtWmc = new AssortWMC("sgordartwmc", item)
      // val wmcart1 = new MSWebMarkupContainer("wmcart1")
      storeSgOrdArtWmc.setOutputMarkupId(true)
      item add storeSgOrdArtWmc

      val ordArtEntity = item.getModelObject()
      storeSgOrdArtWmc.add(new MSLabel("artNo", VarModel(ordArtEntity.artNr)))
      storeSgOrdArtWmc.add(new MSLabel("varNo", VarModel(ordArtEntity.varNr)))
      storeSgOrdArtWmc.add(new MSLabel("gebiNo", VarModel(ordArtEntity.gebiNr)))
      storeSgOrdArtWmc.add(new MSLabel("subSysNo", VarModel(ordArtEntity.subSysNr)))
      storeSgOrdArtWmc.add(new MSLabel("desc", VarModel(ordArtEntity.artDesc)))
      storeSgOrdArtWmc.add(new MSLabel("varDesc", VarModel(ordArtEntity.varDesc)))
      storeSgOrdArtWmc.add(new MSLabel("openorddeldate", VarModel(RootApp.dateFormat.format(ordArtEntity.deliveryDate))))
      storeSgOrdArtWmc.add(new MSLabel("openorderqty", VarModel(ordArtEntity.OrdQty)))
      storeSgOrdArtWmc.add(new MSLabel("openordno", VarModel(if(ordArtEntity.orderNr == 0)""  else ordArtEntity.orderNr)))
      storeSgOrdArtWmc.add(new MSLabel("openordmetromail", VarModel(if(ordArtEntity.promoId == 0)"" else ordArtEntity.promoId)))
      storeSgOrdArtWmc.add(new MSLabel("skubdlnr", VarModel(if(ordArtEntity.skuBdl == 0)"" else ordArtEntity.skuBdl)))
      
      item add storeSgOrdArtWmc
    } // end of populateItem
  } // end of sg oepn order list DataView object
  ordArtDataView.setItemsPerPage(20)
  sgOrdArtInfowmc.add(ordArtDataView)

  /** Adding the Open orders list pager */
  var ordArtListPager = new MSPagingNavigatorWithSizeControl("pager", ordArtDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
     c.setVisible(s)
    }) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      target add sgOrdArtInfowmc
    } // end of onAjaxEvent 
  }
  sgOrdArtInfowmc.add(ordArtListPager)

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", storeQtySGOrdArtForm,
    (target: AjaxRequestTarget, form: Form[_]) => {
      model.close(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  sgOrdArtInfowmc.add(okButton)

}