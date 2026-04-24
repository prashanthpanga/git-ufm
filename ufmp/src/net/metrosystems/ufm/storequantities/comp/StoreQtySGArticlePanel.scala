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
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.ufm.suppliercommunication.entity.common.FormaterUtil
import net.metrosystems.ufm.common.util.UFMUtils

class StoreQtySGArticlePanel(model: ModalWindow, id: String, var sgArtList: ListBuffer[SQSalesInfoEntity], mainPage: StoreQtyScreen, is15DaysReq: Boolean = false) extends Panel(id) {
  val _masterList: ListBuffer[SQSalesInfoEntity] = new ListBuffer()
  val salesListWithQty = ListBuffer[SQSalesInfoEntity]()
  val salesListWithOutQty = ListBuffer[SQSalesInfoEntity]()
  
  if(is15DaysReq)sgArtList.groupBy(_.avg).map(ele => if(ele._2.foldLeft(0f)(_ + _.sales15DaysTot) > 0)salesListWithQty.++=(ele._2) else salesListWithOutQty.++=(ele._2)  )
  else sgArtList.groupBy(_.avg).map(ele => if(ele._2.foldLeft(0f)(_ + _.sales7DaysTot) > 0)salesListWithQty.++=(ele._2) else salesListWithOutQty.++=(ele._2)  )
  _masterList.++=(salesListWithQty.sortBy(ele => (ele.artNr, ele.varNr, ele.gebiNr, ele.salesTypeNumber)))
  _masterList.++=(salesListWithOutQty.sortBy(ele => (ele.artNr, ele.varNr, ele.gebiNr, ele.salesTypeNumber)))

  var qtytabIndex = 0
  var commnetTabIndex = (sgArtList.size * 2) + 2
  var parent = new GeneralParameter()
  val session = getSession().asInstanceOf[RootSession]
  var currArtListPage = 1
  /** Size of the page in page navigator for article list data view */
  var pageSize = 20
  val storeQtySGArtForm = new Form("sgartform")
  add(storeQtySGArtForm)
  storeQtySGArtForm.setOutputMarkupId(true)

  val sgArtInfowmc = new WebMarkupContainer("sgartmainwmc")
  sgArtInfowmc.setOutputMarkupId(true)
  storeQtySGArtForm.add(sgArtInfowmc)

  val currentDate = new Date()
  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]()

  var storeqtymon = new MSLabel("storeqtymon", VarModel(mainPage.validate.getweekdayLable(currentDate, -1)))
  sgArtInfowmc.add(storeqtymon)

  var storeqtytue = new MSLabel("storeqtytue", VarModel(mainPage.validate.getweekdayLable(currentDate, -2)))
  sgArtInfowmc.add(storeqtytue)

  var storeqtywed = new MSLabel("storeqtywed", VarModel(mainPage.validate.getweekdayLable(currentDate, -3)))
  sgArtInfowmc.add(storeqtywed)

  var storeqtythurs = new MSLabel("storeqtythurs", VarModel(mainPage.validate.getweekdayLable(currentDate, -4)))
  sgArtInfowmc.add(storeqtythurs)

  var storeqtyfri = new MSLabel("storeqtyfri", VarModel(mainPage.validate.getweekdayLable(currentDate, -5)))
  sgArtInfowmc.add(storeqtyfri)

  var storeqtysat = new MSLabel("storeqtysat", VarModel(mainPage.validate.getweekdayLable(currentDate, -6)))
  sgArtInfowmc.add(storeqtysat)

  var storeqtysun = new MSLabel("storeqtysun", VarModel(mainPage.validate.getweekdayLable(currentDate, -7)))
  sgArtInfowmc.add(storeqtysun)
  
  /** Based on the is15DaysReq parameter, 7 or 15 days data has been shown*/
  val fifteenDaysLabelWmc = new WebMarkupContainer("15DayslWmc") {
    override protected def onConfigure() = {
      setVisibilityAllowed(is15DaysReq)
    }
  }
  fifteenDaysLabelWmc.setOutputMarkupId(true)
  var storeqtymonday = new MSLabel("storeqtymonday", VarModel(mainPage.validate.getweekdayLable(currentDate, -8)))
  fifteenDaysLabelWmc.add(storeqtymonday)

  var storeqtytuesday = new MSLabel("storeqtytuesday", VarModel(mainPage.validate.getweekdayLable(currentDate, -9)))
  fifteenDaysLabelWmc.add(storeqtytuesday)

  var storeqtywednesday = new MSLabel("storeqtywednesday", VarModel(mainPage.validate.getweekdayLable(currentDate, -10)))
  fifteenDaysLabelWmc.add(storeqtywednesday)

  var storeqtythursday = new MSLabel("storeqtythursday", VarModel(mainPage.validate.getweekdayLable(currentDate, -11)))
  fifteenDaysLabelWmc.add(storeqtythursday)

  var storeqtyfriday = new MSLabel("storeqtyfriday", VarModel(mainPage.validate.getweekdayLable(currentDate, -12)))
  fifteenDaysLabelWmc.add(storeqtyfriday)

  var storeqtysaturday = new MSLabel("storeqtysaturday", VarModel(mainPage.validate.getweekdayLable(currentDate, -13)))
  fifteenDaysLabelWmc.add(storeqtysaturday)

  var storeqtysunday = new MSLabel("storeqtysunday", VarModel(mainPage.validate.getweekdayLable(currentDate, -14)))
  fifteenDaysLabelWmc.add(storeqtysunday)
  var storeqtymonday1 = new MSLabel("storeqtymonday1", VarModel(mainPage.validate.getweekdayLable(currentDate, -15)))
  fifteenDaysLabelWmc.add(storeqtymonday1)
  sgArtInfowmc.add(fifteenDaysLabelWmc)

  var ldv1 = new ListDataProvider[SQSalesInfoEntity](_masterList)
  
 /** start of Sg level article list table */
  var artDataView = new DataView[SQSalesInfoEntity]("sqpdtable", ldv1) {
    val serialVersionUID = 1L
    // add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[SQSalesInfoEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.
      val storeSgArtWmc = new AssortWMC("storesgartwmc", item)
      storeSgArtWmc.setOutputMarkupId(true)
      item add storeSgArtWmc

      val salesInfoEntity = item.getModelObject()
      val artNr = salesInfoEntity.artNr + FormaterUtil.getLeftFormattedString(salesInfoEntity.varNr.toString(), 3, "0") + FormaterUtil.getLeftFormattedString(salesInfoEntity.gebiNr.toString(), 3, "0")
      storeSgArtWmc.add(new MSLabel("artNo", VarModel(if (salesInfoEntity.salesTypeNumber == 2) "" else salesInfoEntity.artNr)))
      storeSgArtWmc.add(new MSLabel("varNo", VarModel(if (salesInfoEntity.salesTypeNumber == 2) "" else salesInfoEntity.varNr)))
      storeSgArtWmc.add(new MSLabel("gebiNo", VarModel(if (salesInfoEntity.salesTypeNumber == 2) "" else salesInfoEntity.gebiNr)))
      storeSgArtWmc.add(new MSLabel("subSysNo", VarModel(if(salesInfoEntity.salesTypeNumber == 2) "" else salesInfoEntity.subSysNr)))
      storeSgArtWmc.add(new MSLabel("desc", VarModel(if (salesInfoEntity.salesTypeNumber == 2) "" else salesInfoEntity.artDesc)))
      storeSgArtWmc.add(new MSLabel("varDesc", VarModel(if (salesInfoEntity.salesTypeNumber == 2) "" else salesInfoEntity.varDesc)))
      storeSgArtWmc.add(new MSLabel("salesType", VarModel(mainPage.getKeyVal(salesInfoEntity.salesType))))
      storeSgArtWmc.add(new MSLabel("monSale", VarModel(checkZero(salesInfoEntity.sale_1))))
      storeSgArtWmc.add(new MSLabel("tueSale", VarModel(checkZero(salesInfoEntity.sale_2))))
      storeSgArtWmc.add(new MSLabel("wedSale", VarModel(checkZero(salesInfoEntity.sale_3))))
      storeSgArtWmc.add(new MSLabel("thursSale", VarModel(checkZero(salesInfoEntity.sale_4))))
      storeSgArtWmc.add(new MSLabel("friSale", VarModel(checkZero(salesInfoEntity.sale_5))))
      storeSgArtWmc.add(new MSLabel("satSale", VarModel(checkZero(salesInfoEntity.sale_6))))
      storeSgArtWmc.add(new MSLabel("sunSale", VarModel(checkZero(salesInfoEntity.sale_7))))
        
        /** Based on the is15DaysReq parameter, 7 or 15 days data has been shown*/ 
      val fifteenDaysWmc = new WebMarkupContainer("15DaysWmc") {
        override protected def onConfigure() = {
          setVisibilityAllowed(is15DaysReq)
        }
      }
      fifteenDaysWmc.setOutputMarkupId(true)
      fifteenDaysWmc.add(new MSLabel("mondaySale", VarModel(checkZero(salesInfoEntity.sale_8))).setVisible(true))
      fifteenDaysWmc.add(new MSLabel("tuesdaySale", VarModel(checkZero(salesInfoEntity.sale_9))).setVisible(true))
      fifteenDaysWmc.add(new MSLabel("wednesdaySale", VarModel(checkZero(salesInfoEntity.sale_10))).setVisible(true))
      fifteenDaysWmc.add(new MSLabel("thursdaySale", VarModel(checkZero(salesInfoEntity.sale_11))).setVisible(true))
      fifteenDaysWmc.add(new MSLabel("fridaySale", VarModel(checkZero(salesInfoEntity.sale_12))).setVisible(true))
      fifteenDaysWmc.add(new MSLabel("saturdaySale", VarModel(checkZero(salesInfoEntity.sale_13))).setVisible(true))
      fifteenDaysWmc.add(new MSLabel("sundaySale", VarModel(checkZero(salesInfoEntity.sale_14))).setVisible(true))
      fifteenDaysWmc.add(new MSLabel("moonday1sale", VarModel(checkZero(salesInfoEntity.sale_15))).setVisible(true))
      storeSgArtWmc.add(fifteenDaysWmc)
      storeSgArtWmc.add(new MSLabel("storeqtystock", VarModel(checkZero(salesInfoEntity.stock))))

      item add storeSgArtWmc
    } // end of populateItem
  } // end of Sg art List  DataView object

  artDataView.setItemsPerPage(20)
  // end of createDataView  
  sgArtInfowmc.add(artDataView)

  /** Adding the article list pager */
  var sgArtInfoListPager = new MSPagingNavigatorWithSizeControl("pager", artDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
      /**  When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time.*/
      mainPage.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
      c.setVisible(s)
    }) {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      target add sgArtInfowmc
    } // end of onAjaxEvent 
  }
  sgArtInfowmc.add(sgArtInfoListPager)

  /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", storeQtySGArtForm,
    (target: AjaxRequestTarget, form: Form[_]) => {
      model.close(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {})
  sgArtInfowmc.add(okButton)

   /** To set empty value to the zeros*/
  
  def checkZero( value:Float)={
    if (value==0) "" else UFMUtils.Round(value,2)
  }
}