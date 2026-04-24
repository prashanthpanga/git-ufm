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
import scala.collection.JavaConversions._
import net.metrosystems.base.util.DateUtil
import java.util.Date
import net.metrosystems.ufm.generalparameter.GeneralParameter
import org.apache.wicket.markup.html.list.ListView
import net.metrosystems.ufm.storequantities.entity.SQSalesInfoEntity
import net.metrosystems.ufm.storequantities.entity.SQSalesInfoEntity
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.link.MSAjaxSubmitLink
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootAppConstants

class StoreQty15DaysSGArtPanel(model: ModalWindow, id: String, var masterList: ListBuffer[SQSalesInfoEntity],var sgArtList: ListBuffer[SQSalesInfoEntity], mainPage: StoreQtyScreen) extends Panel(id) {
  val _masterList: ListBuffer[SQSalesInfoEntity] = new ListBuffer()
  _masterList.++=:(masterList.sortBy(ele => (ele.artNr, ele.varNr, ele.gebiNr, ele.salesTypeNumber)))

  val currentDate = DateUtil.today

  var sgNr = mainPage.ArtDetailsPanel.sgNr
  val sgNrLable = mainPage.getKeyVal("lsgNo")
  val storeQtyArtDetailsForm = new Form("storeQtyArtDetailsForm")
  add(storeQtyArtDetailsForm)
  storeQtyArtDetailsForm.setOutputMarkupId(true)
  var sgModal = new MSModalWindow("sgmodal")
  storeQtyArtDetailsForm.add(sgModal)

  val artwmc = new WebMarkupContainer("artwmc")
  artwmc.setOutputMarkupId(true)
  storeQtyArtDetailsForm.add(artwmc)

  // set the aggrigated values.
  setSalesSumValue()

  var sgDay1Tot: Float = _
  var sgDay2Tot: Float = _
  var sgDay3Tot: Float = _
  var sgDay4Tot: Float = _
  var sgDay5Tot: Float = _
  var sgDay6Tot: Float = _
  var sgDay7Tot: Float = _
  var sgDay8Tot: Float = _
  var sgDay9Tot: Float = _
  var sgDay10Tot: Float = _
  var sgDay11Tot: Float = _
  var sgDay12Tot: Float = _
  var sgDay13Tot: Float = _
  var sgDay14Tot: Float = _
  var sgDay15Tot: Float = _

  var sgStockTot: Float = _

  artwmc.add(MSAjaxLink("callSGArtInfoPanelLnk",
    (target: AjaxRequestTarget) => {
      showSGArtInfoModal(target, sgModal, sgArtList)
    })(MSCompSettings(() => true, () => (sgNr !=0))).add(new MSLabel("sglink", VarModel(if(sgNr!=0)(sgNrLable + sgNr)else (sgNrLable + "")))))

    /* fifteen days sales  history data of article in particular s/g number  */
  var sgDay1tot = new MSLabel("sgDay1tot", VarModel(checkZero(sgDay1Tot)))
  artwmc.add(sgDay1tot)

  var sgDay2tot = new MSLabel("sgDay2tot", VarModel(checkZero(sgDay2Tot)))
  artwmc.add(sgDay2tot)

  var sgDay3tot = new MSLabel("sgDay3tot", VarModel(checkZero(sgDay3Tot)))
  artwmc.add(sgDay3tot)

  var sgDay4tot = new MSLabel("sgDay4tot", VarModel(checkZero(sgDay4Tot)))
  artwmc.add(sgDay4tot)

  var sgDay5tot = new MSLabel("sgDay5tot", VarModel(checkZero(sgDay5Tot)))
  artwmc.add(sgDay5tot)

  var sgDay6tot = new MSLabel("sgDay6tot", VarModel(checkZero(sgDay6Tot)))
  artwmc.add(sgDay6tot)

  var sgDay7tot = new MSLabel("sgDay7tot", VarModel(checkZero(sgDay7Tot)))
  artwmc.add(sgDay7tot)

  var sgDay8tot = new MSLabel("sgDay8tot", VarModel(checkZero(sgDay8Tot)))
  artwmc.add(sgDay8tot)

  var sgDay9tot = new MSLabel("sgDay9tot", VarModel(checkZero(sgDay9Tot)))
  artwmc.add(sgDay9tot)

  var sgDay10tot = new MSLabel("sgDay10tot", VarModel(checkZero(sgDay10Tot)))
  artwmc.add(sgDay10tot)

  var sgDay11tot = new MSLabel("sgDay11tot", VarModel(checkZero(sgDay11Tot)))
  artwmc.add(sgDay11tot)

  var sgDay12tot = new MSLabel("sgDay12tot", VarModel(checkZero(sgDay12Tot)))
  artwmc.add(sgDay12tot)

  var sgDay13tot = new MSLabel("sgDay13tot", VarModel(checkZero(sgDay13Tot)))
  artwmc.add(sgDay13tot)

  var sgDay14tot = new MSLabel("sgDay14tot", VarModel(checkZero(sgDay14Tot)))
  artwmc.add(sgDay14tot)

  var sgDay15tot = new MSLabel("sgDay15tot", VarModel(checkZero(sgDay15Tot)))
  artwmc.add(sgDay15tot)

  var sgStockTotal = new MSLabel("sgtotalstock", VarModel(checkZero(sgStockTot)))
  artwmc.add(sgStockTotal)
  /* To display dayLable in Sales history table based on the transaction date */
  var storeqtyDay1 = new MSLabel("storeqtyDay1", VarModel(mainPage.validate.getweekdayLable(currentDate, -1)))
  artwmc.add(storeqtyDay1)
 
  var storeqtyDay2 = new MSLabel("storeqtyDay2", VarModel(mainPage.validate.getweekdayLable(currentDate, -2)))
  artwmc.add(storeqtyDay2)

  var storeqtyDay3 = new MSLabel("storeqtyDay3", VarModel(mainPage.validate.getweekdayLable(currentDate, -3)))
  artwmc.add(storeqtyDay3)

  var storeqtyDay4 = new MSLabel("storeqtyDay4", VarModel(mainPage.validate.getweekdayLable(currentDate, -4)))
  artwmc.add(storeqtyDay4)

  var storeqtyDay5 = new MSLabel("storeqtyDay5", VarModel(mainPage.validate.getweekdayLable(currentDate, -5)))
  artwmc.add(storeqtyDay5)

  var storeqtyDay6 = new MSLabel("storeqtyDay6", VarModel(mainPage.validate.getweekdayLable(currentDate, -6)))
  artwmc.add(storeqtyDay6)

  var storeqtyDay7 = new MSLabel("storeqtyDay7", VarModel(mainPage.validate.getweekdayLable(currentDate, -7)))
  artwmc.add(storeqtyDay7)
  var storeqtyDay8 = new MSLabel("storeqtyDay8", VarModel(mainPage.validate.getweekdayLable(currentDate, -8)))
  artwmc.add(storeqtyDay8)

  var storeqtyDay9 = new MSLabel("storeqtyDay9", VarModel(mainPage.validate.getweekdayLable(currentDate, -9)))
  artwmc.add(storeqtyDay9)

  var storeqtyDay10 = new MSLabel("storeqtyDay10", VarModel(mainPage.validate.getweekdayLable(currentDate, -10)))
  artwmc.add(storeqtyDay10)

  var storeqtyDay11 = new MSLabel("storeqtyDay11", VarModel(mainPage.validate.getweekdayLable(currentDate, -11)))
  artwmc.add(storeqtyDay11)

  var storeqtyDay12 = new MSLabel("storeqtyDay12", VarModel(mainPage.validate.getweekdayLable(currentDate, -12)))
  artwmc.add(storeqtyDay12)

  var storeqtyDay13 = new MSLabel("storeqtyDay13", VarModel(mainPage.validate.getweekdayLable(currentDate, -13)))
  artwmc.add(storeqtyDay13)

  var storeqtyDay14 = new MSLabel("storeqtyDay14", VarModel(mainPage.validate.getweekdayLable(currentDate, -14)))
  artwmc.add(storeqtyDay14)
  var storeqtyDay15 = new MSLabel("storeqtyDay15", VarModel(mainPage.validate.getweekdayLable(currentDate, -15)))
  artwmc.add(storeqtyDay15)

  var day1SalesTot: Float = _
  var day2SalesTot: Float = _
  var day3SalesTot: Float = _
  var day4SalesTot: Float = _
  var day5SalesTot: Float = _
  var day6SalesTot: Float = _
  var day7SalesTot: Float = _
  var day8SalesTot: Float = _
  var day9SalesTot: Float = _
  var day10SalesTot: Float = _
  var day11SalesTot: Float = _
  var day12SalesTot: Float = _
  var day13SalesTot: Float = _
  var day14SalesTot: Float = _
  var day15SalesTot: Float = _
  var sumOfTotalSales: Float = _
  /* sales history footer totals for 15 days */
  var day1total = new MSLabel("day1total", VarModel(checkZero(day1SalesTot)))
  artwmc.add(day1total)

  var day2total = new MSLabel("day2total", VarModel(checkZero(day2SalesTot)))
  artwmc.add(day2total)

  var day3total = new MSLabel("day3total", VarModel(checkZero(day3SalesTot)))
  artwmc.add(day3total)

  var day4total = new MSLabel("day4total", VarModel(checkZero(day4SalesTot)))
  artwmc.add(day4total)

  var day5total = new MSLabel("day5total", VarModel(checkZero(day5SalesTot)))
  artwmc.add(day5total)

  var day6total = new MSLabel("day6total", VarModel(checkZero(day6SalesTot)))
  artwmc.add(day6total)

  var day7total = new MSLabel("day7total", VarModel(checkZero(day7SalesTot)))
  artwmc.add(day7total)
  var day8total = new MSLabel("day8total", VarModel(checkZero(day8SalesTot)))
  artwmc.add(day8total)
  var day9total = new MSLabel("day9total", VarModel(checkZero(day9SalesTot)))
  artwmc.add(day9total)
  var day10total = new MSLabel("day10total", VarModel(checkZero(day10SalesTot)))
  artwmc.add(day10total)
  var day11total = new MSLabel("day11total", VarModel(checkZero(day11SalesTot)))
  artwmc.add(day11total)
  var day12total = new MSLabel("day12total", VarModel(checkZero(day12SalesTot)))
  artwmc.add(day12total)
  var day13total = new MSLabel("day13total", VarModel(checkZero(day13SalesTot)))
  artwmc.add(day13total)
  var day14total = new MSLabel("day14total", VarModel(checkZero(day14SalesTot)))
  artwmc.add(day14total)
  var day15total = new MSLabel("day15total", VarModel(checkZero(day15SalesTot)))
  artwmc.add(day15total)   
  var totalOfToal = new MSLabel("totalOfTotal", VarModel(checkZero(sumOfTotalSales)))
  artwmc.add(totalOfToal)
  /* To create the article list data view */
  var ldv1 = new ListDataProvider[SQSalesInfoEntity](_masterList)
  var artDataView = new DataView[SQSalesInfoEntity]("articleList", ldv1) {
    val serialVersionUID = 1L
    // add(new setTabFocusOnLoad())
    @Override
    def populateItem(item: Item[SQSalesInfoEntity]) {
      /* Reassign the page size, if user changes the page size */
      var isPageChanged = false
      var itemsPerPage = getItemsPerPage

      val wmcart1 = new AssortWMC("wmcart1", item)

      wmcart1.setOutputMarkupId(true)
      item add wmcart1

      val salesInfoEntity = item.getModelObject()
      
       var totalSellOutSale : Float = 0f

      wmcart1.add(new MSLabel("salesType", VarModel(mainPage.getKeyVal(salesInfoEntity.salesType))))
      wmcart1.add(new MSLabel("day1sale", VarModel(checkZero(salesInfoEntity.sale_1))))
      wmcart1.add(new MSLabel("day2sale", VarModel(checkZero(salesInfoEntity.sale_2))))
      wmcart1.add(new MSLabel("day3sale", VarModel(checkZero(salesInfoEntity.sale_3))))
      wmcart1.add(new MSLabel("day4sale", VarModel(checkZero(salesInfoEntity.sale_4))))
      wmcart1.add(new MSLabel("day5sale", VarModel(checkZero(salesInfoEntity.sale_5))))
      wmcart1.add(new MSLabel("day6sale", VarModel(checkZero(salesInfoEntity.sale_6))))
      wmcart1.add(new MSLabel("day7sale", VarModel(checkZero(salesInfoEntity.sale_7))))
      wmcart1.add(new MSLabel("day8sale", VarModel(checkZero(salesInfoEntity.sale_8))))
      wmcart1.add(new MSLabel("day9sale", VarModel(checkZero(salesInfoEntity.sale_9))))
      wmcart1.add(new MSLabel("day10sale", VarModel(checkZero(salesInfoEntity.sale_10))))
      wmcart1.add(new MSLabel("day11sale", VarModel(checkZero(salesInfoEntity.sale_11))))
      wmcart1.add(new MSLabel("day12sale", VarModel(checkZero(salesInfoEntity.sale_12))))
      wmcart1.add(new MSLabel("day13sale", VarModel(checkZero(salesInfoEntity.sale_13))))
      wmcart1.add(new MSLabel("day14sale", VarModel(checkZero(salesInfoEntity.sale_14))))
      wmcart1.add(new MSLabel("day15sale", VarModel(checkZero(salesInfoEntity.sale_15))))
      wmcart1.add(new MSLabel("storeqtystock", VarModel(checkZero(salesInfoEntity.stock))))
      wmcart1.add(new MSLabel("storeqtydms", VarModel(checkZero(salesInfoEntity.DMS)))) 
      wmcart1.add(new MSLabel("storeqtysales", VarModel(checkZero(salesInfoEntity.sales15DaysTot))))
      item add wmcart1
    } // end of populateItem
    // end of art list DataView object
    // end of createDataView  
  }

  artwmc.add(artDataView)
  
/** To set the sum of sales of articles in that particular s/g level */
  def setSalesSumValue() {
    sgDay1Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_1)
    sgDay2Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_2)
    sgDay3Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_3)
    sgDay4Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_4)
    sgDay5Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_5)
    sgDay6Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_6)
    sgDay7Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_7)
    sgDay8Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_8)
    sgDay9Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_9)
    sgDay10Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_10)
    sgDay11Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_11)
    sgDay12Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_12)
    sgDay13Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_13)
    sgDay14Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_14)
    sgDay15Tot = sgArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_15)
    sgStockTot = sgDay1Tot + sgDay2Tot + sgDay3Tot + sgDay4Tot + sgDay5Tot + sgDay6Tot+ sgDay7Tot + sgDay8Tot + sgDay9Tot + sgDay10Tot + sgDay11Tot + sgDay12Tot + sgDay13Tot + sgDay14Tot + sgDay15Tot

    day1SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_1)
      qtp
    }
    day2SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_2)
      qtp
    }
    day3SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_3)
      qtp
    }
    day4SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_4)
      qtp
    }
    day5SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_5)
      qtp
    }
    day6SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_6)
      qtp
    }
    day7SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_7)
      qtp
    }
    day8SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_8)
      qtp
    }
    day9SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_9)
      qtp
    }
    day10SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_10)
      qtp
    }
    day11SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_11)
      qtp
    }
    day12SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_12)
      qtp
    }
    day13SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_13)
      qtp
    }
    day14SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_14)
      qtp
    }
    day15SalesTot = {
      val qtp = _masterList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_15)
      qtp
    }
    sumOfTotalSales =
    {
      val qtp = day1SalesTot + day2SalesTot + day3SalesTot + day4SalesTot + day5SalesTot + day6SalesTot + day7SalesTot + day8SalesTot + day9SalesTot + day10SalesTot + day11SalesTot + day12SalesTot + day13SalesTot + day14SalesTot + day15SalesTot
      qtp
    }
  }
  /**
   * SG Art Info modal window
   */
  def showSGArtInfoModal(target: AjaxRequestTarget, modal: ModalWindow, sqae: ListBuffer[SQSalesInfoEntity]) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val modalpanel = new StoreQtySGArticlePanel(modal, modal.getContentId, sqae.filter(ele => (ele.salesType.equals(RootAppConstants.STANDARD_SALES) || ele.salesType.equals(RootAppConstants.PROMOTION_SALES))), mainPage,true)
    modal.setContent(modalpanel)
    modal.setTitle("S/G Sales info")
    modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    modal.setAutoSize(true)
    modal.show(target)
  } // SG Art Info modal window
   /**
   * To respond OK button
   */
  var okButton = MSAjaxSubmitLink("ok", storeQtyArtDetailsForm,
    (target: AjaxRequestTarget, form: Form[_]) => {
      model.close(target)
    },
  (target: AjaxRequestTarget, form: Form[_]) => {})
  artwmc.add(okButton)
   def checkZero( value:Float)={
    if (value==0) "" else UFMUtils.Round(value,2)
  }
}
