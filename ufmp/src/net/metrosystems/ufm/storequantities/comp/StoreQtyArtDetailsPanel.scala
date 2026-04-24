package net.metrosystems.ufm.storequantities.comp
import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.{ ListBuffer, ListMap, LinkedHashMap }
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
import net.metrosystems.base.web.component.MSModalWindow
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.util.MSCompSettings
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.component.wmc.AssortWMC
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.model.VarModel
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
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.storequantities.entity.SQOpenOrdersEntity
import net.metrosystems.ufm.storequantities.entity.SQStockSummaryEntity
import java.sql.SQLException
import java.sql.{ PreparedStatement}
import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer

class StoreQtyArtDetailsPanel(id: String, mainPage: StoreQtyScreen) extends Panel(id) {


  var _artPromoEntityList: ListBuffer[ArticlePromotionEntity] = new ListBuffer()
  var _salesHistoryEntityList: ListBuffer[SQSalesInfoEntity] = new ListBuffer()
  var _salesHistoryArtList: ListBuffer[SQSalesInfoEntity] = new ListBuffer()
  var _openOrderEntityList: ListBuffer[SQOpenOrderArticleEntity] = new ListBuffer()
  var _openOrderArtList: ListBuffer[SQOpenOrderArticleEntity] = new ListBuffer()
  var stockSummaryEntity: SQStockSummaryEntity = null
  var moveHistoryEntity: SQMoveHistoryEntity = null
  var addlInfoEntity: SQAdlOrderInfoEntity = null
  var moveWSHistoryEntity : ListBuffer[SQMoveHistoryEntity] = new ListBuffer() 
  val currentDate = DateUtil.today
  val sgNrLable = mainPage.getKeyVal("lsgNo")
  var sgNr = 0
  var stock: Float = 0f
  private var expDays = ""
  var hmFilterdArtMD     = new scala.collection.immutable.HashMap[ArtVarGeb,ArticleInfoEntity]
  var cfaCheck = if(mainPage.selFLEnty != null) mainPage.cfaNumberCheck(mainPage.selFLEnty.puar.toInt) else false

  val storeQtyArtDetailsForm = new Form("storeQtyArtDetailsForm")
  add(storeQtyArtDetailsForm)
  storeQtyArtDetailsForm.setOutputMarkupId(true)
  var sgModal = new MSModalWindow("sgmodal")
  storeQtyArtDetailsForm.add(sgModal)

  val artInfowmc = new WebMarkupContainer("articleInfoReq")
  val artwmc = new WebMarkupContainer("artwmc")
  val ordSgWmc = new WebMarkupContainer("ordsgwmc")
  val orderwmc = new WebMarkupContainer("orderwmc")
  val movehistorywmc = new WebMarkupContainer("movehistorywmc")
  val shrinkagewmc = new WebMarkupContainer("shrinkagewmc")
  val monthysaleshistorywmc = new WebMarkupContainer("monthysaleshistorywmc")
  val promowmc = new WebMarkupContainer("promowmc")
  val orderInfowmc = new WebMarkupContainer("orderInfowmc")
  val stockDetailswmc = new WebMarkupContainer("stockdetailswmc")
  val articeStatuswmc = new WebMarkupContainer("articeStatuswmc")

  artInfowmc.setOutputMarkupId(true)
  artwmc.setOutputMarkupId(true)
  ordSgWmc.setOutputMarkupId(true)
  orderwmc.setOutputMarkupId(true)
  movehistorywmc.setOutputMarkupId(true)
  shrinkagewmc.setOutputMarkupId(true)
  monthysaleshistorywmc.setOutputMarkupId(true)
  promowmc.setOutputMarkupId(true)
  orderInfowmc.setOutputMarkupId(true)
  stockDetailswmc.setOutputMarkupId(true)
  articeStatuswmc.setOutputMarkupId(true)
  orderwmc.add(ordSgWmc)
  storeQtyArtDetailsForm.add(artInfowmc)

  /** This attribute holds the currently selected article for which the DC information is shown
     By making it an attribute, it is possible to access it also in the DC or Store Panel */
  var selectedArticle: StoreQtyArticleEntity = mainPage.storeQtyPanel.selectedArticle
  var linkMap = LinkedHashMap[String, AjaxLink[String] with java.io.Serializable]();

  /* Set the article information to the entites list */
  if(RootApp.isUFOAttributesReq)setData(selectedArticle)

  def setData(enty: StoreQtyArticleEntity) {
    selectedArticle = enty
    if (selectedArticle != null) {
      val sgEntites = mainPage.hmSQSGEntities
      sgNr = selectedArticle.sortGrpNr
      _artPromoEntityList.clear()
      _artPromoEntityList.appendAll(selectedArticle.promoList.sortWith((a,b)=> a.validFrom>b.validFrom))
      addlInfoEntity = selectedArticle.adlInfoEntity
      moveHistoryEntity = selectedArticle.moveHistoryEntity
      moveWSHistoryEntity = selectedArticle.moveWSHistoryEntity
      stockSummaryEntity = selectedArticle.stockSummaryEntity
      stock = selectedArticle.storeOpenStock
      expDays = selectedArticle.getExpiryDays
      _salesHistoryEntityList.clear; _salesHistoryArtList.clear; _openOrderEntityList.clear; _openOrderArtList.clear
      _salesHistoryEntityList.++=(loadHistEntityLst(selectedArticle).sortBy(_.salesTypeNumber))
       var movieopenOrders = selectedArticle.openOrdersList
      (sgEntites.contains(sgNr) match {
        case true => {
          val sgEntity = sgEntites.get(sgNr).get
          if (sgEntity.openOrdersList.contains(selectedArticle.avg)) _openOrderEntityList.++=(sgEntity.openOrdersList.get(selectedArticle.avg).get.sortBy(_.deliveryDate))

          if (mainPage.isMovieEnable) {
            //To get openOrders from UFM in That pick currentDay Orders Only.
            var todayOrders = _openOrderEntityList.filter(ele => ele.orderDate == currentDate)
               todayOrders = todayOrders.map(ele=> {
              movieopenOrders.filter(movieEnty =>
                ((movieEnty.orderNr.toString) == getFormatedOrderNr(ele.orderNr.toString)) && (movieEnty.orderDate == ele.orderDate)
                  && (movieEnty.deliveryDate == ele.deliveryDate) && (movieEnty.OrdQty == ele.OrdQty)).headOption match {
                case Some(x) => {x.colorCode= ele.colorCode; x.promoId = ele.promoId; x}
                case None => ele
              }
            })

            //To get openOrders from MOVIE Application & Check with UFM openOrders
            val movieOrders = movieopenOrders.filterNot(ele => ele.orderDate == currentDate).map(movieEnty => {
              _openOrderEntityList.filter(ele => (getFormatedOrderNr(ele.orderNr.toString) == movieEnty.orderNr.toString) && ele.orderDate == movieEnty.orderDate
                && ele.deliveryDate == movieEnty.deliveryDate && (ele.OrdQty == movieEnty.OrdQty)).headOption match {
                case Some(x) =>{movieEnty.colorCode= x.colorCode; movieEnty.promoId = x.promoId; movieEnty}
                case None    => movieEnty.colorCode = "G"; movieEnty
              }
            })

            _openOrderEntityList.clear
            todayOrders.map(ele => ele.openOrders = todayOrders.filter(eleOrd => (eleOrd.deliveryDate == ele.deliveryDate) && (!eleOrd.skuBdl.isEmpty()) && (eleOrd.skuBdl != null) && (eleOrd.skuBdl == ele.skuBdl)).foldLeft(0f)(_ + _.OrdQty))
            movieOrders.map(ele => ele.openOrders = movieOrders.filter(eleOrd => (eleOrd.deliveryDate == ele.deliveryDate) && (!eleOrd.skuBdl.isEmpty()) && (eleOrd.skuBdl != null) && (eleOrd.skuBdl == ele.skuBdl)).foldLeft(0f)(_ + _.OrdQty))
            _openOrderEntityList.++=(todayOrders.++=(movieOrders).sortBy(_.deliveryDate)) 
          }
         def getFormatedOrderNr(orderNumber:String) = if(orderNumber.length > 9 ) orderNumber.substring(orderNumber.length()-9) else orderNumber
          _openOrderArtList.++=(sgEntity.openOrdersList.flatMap(_._2))
       /* if(sgNr !=0) _openOrderEntityList.map(ele => ele.openOrders = _openOrderEntityList.filter(eleOrd => (eleOrd.deliveryDate == ele.deliveryDate) && (!eleOrd.skuBdl.isEmpty()) && (eleOrd.skuBdl != null) && (eleOrd.skuBdl == ele.skuBdl)).foldLeft(0f)(_ + _.OrdQty))
         else _openOrderEntityList.map(ele => ele.openOrders = _openOrderEntityList.filter(eleOrd => (eleOrd.deliveryDate == ele.deliveryDate) && (!eleOrd.skuBdl.isEmpty()) && (eleOrd.skuBdl != null) && (eleOrd.skuBdl == ele.skuBdl)).foldLeft(0f)(_ + _.OrdQty))*/
  
         if(sgNr !=0){
          _salesHistoryArtList.++=(sgEntity.salesHistoryList.flatMap(_._2))
          } else _salesHistoryArtList.++=(_salesHistoryEntityList)
        
        }
        case false => ListBuffer[SQSalesInfoEntity]()
      })
      // Calculate the sg level values
      if(moveHistoryEntity == null) moveHistoryEntity = SQMoveHistoryEntity(selectedArticle.sortGrpNr,selectedArticle.artNr,selectedArticle.varNr,selectedArticle.gebiNr,0f)
      if(addlInfoEntity == null ) addlInfoEntity = SQAdlOrderInfoEntity(selectedArticle.artNr,selectedArticle.varNr,selectedArticle.gebiNr)
      if(_salesHistoryArtList.isEmpty){_salesHistoryArtList.++=(_salesHistoryEntityList);adlInfoSalesInfoList(_salesHistoryArtList)}
      setSalesSumValue()
    }
  }
 
  artwmc.add(MSAjaxLink("callSGArtInfoPanelLnk",(target: AjaxRequestTarget) => {showSGArtInfoModal(target, sgModal, _salesHistoryArtList) })(MSCompSettings(() => true, () => (sgNr != 0))).add(new MSLabel("sglink", VarModel(if(sgNr!=0)(sgNrLable + sgNr)else (sgNrLable + "")))))

  // 15 days sales  history info link  in sales history table
  val call15daysArtInfoPanel = (target: AjaxRequestTarget) => {show15DaysArtInfoModal(target, sgModal, _salesHistoryEntityList) }
  val doErrorFunc = (target: AjaxRequestTarget) => { log.debug("********Error occurred***********") }
  MSAjaxLink("call15daysArtInfoPanelLnk", call15daysArtInfoPanel, doErrorFunc, artwmc, toolTip = "15 days info")

var priceRed28Qtyy: Float = _
var priceRed28Valuee: Float = _
var priceRed7Qtyy: Float = _
var priceRed7Valuee: Float = _
var stockRed28Qtyy: Float = _
var stockRed28Valuee: Float = _
var stockRed7Qtyy: Float = _
var stockRed7Valuee: Float = _
var currentYearr:String=_
var TotalQtyy:Float=_
var Datee1:String=_
var Qtyy1:Float=_
var Datee2:String=_
var Qtyy2:Float=_
var Datee3:String=_
var Qtyy3:Float=_
var pastYearr:String=_
var TotalQtyPastt:Float=_
var Datee4:String=_
var Qtyy4:Float=_
var Datee5:String=_
var Qtyy5:Float=_
var Datee6:String=_
var Qtyy6:Float=_

  var sgDay1Tot: Float = _
  var sgDay2Tot: Float = _
  var sgDay3Tot: Float = _
  var sgDay4Tot: Float = _
  var sgDay5Tot: Float = _
  var sgDay6Tot: Float = _
  var sgDay7Tot: Float = _

  var sgStockTot: Float = _
  var sgStockTotSales: Float = _
  var sgMonTotal = new MSLabel("sgday1tot", VarModel(checkZero(sgDay1Tot)))
  artwmc.add(sgMonTotal)

  var sgday2tot = new MSLabel("sgday2tot", VarModel(checkZero(sgDay2Tot)))
  artwmc.add(sgday2tot)

  var sgday3tot = new MSLabel("sgday3tot", VarModel(checkZero(sgDay3Tot)))
  artwmc.add(sgday3tot)

  var sgday4tot = new MSLabel("sgday4tot", VarModel(checkZero(sgDay4Tot)))
  artwmc.add(sgday4tot)

  var sgday5tot = new MSLabel("sgday5tot", VarModel(checkZero(sgDay5Tot)))
  artwmc.add(sgday5tot)

  var sgday6tot = new MSLabel("sgday6tot", VarModel(checkZero(sgDay6Tot)))
  artwmc.add(sgday6tot)

  var sgday7tot = new MSLabel("sgday7tot", VarModel(checkZero(sgDay7Tot)))
  artwmc.add(sgday7tot)
  var sgStockTotal = new MSLabel("sgtotalstock", VarModel(checkZero(sgStockTot)))
  artwmc.add(sgStockTotal)
  var salessgStockTotal = new MSLabel("salesLnk", VarModel(checkZero(sgStockTotSales)))
  artwmc.add(salessgStockTotal)
  /* To display dayLable in Sales history table based on the transaction date */
  var day1storeqty = new MSLabel("day1storeqty", VarModel(mainPage.validate.getweekdayLable(currentDate, -1)))
  artwmc.add(day1storeqty)

  var day2storeqty = new MSLabel("day2storeqty", VarModel(mainPage.validate.getweekdayLable(currentDate, -2)))
  artwmc.add(day2storeqty)

  var day3storeqty = new MSLabel("day3storeqty", VarModel(mainPage.validate.getweekdayLable(currentDate, -3)))
  artwmc.add(day3storeqty)

  var day4storeqty = new MSLabel("day4storeqty", VarModel(mainPage.validate.getweekdayLable(currentDate, -4)))
  artwmc.add(day4storeqty)

  var day5storeqty = new MSLabel("day5storeqty", VarModel(mainPage.validate.getweekdayLable(currentDate, -5)))
  artwmc.add(day5storeqty)

  var day6storeqty = new MSLabel("day6storeqty", VarModel(mainPage.validate.getweekdayLable(currentDate, -6)))
  artwmc.add(day6storeqty)

  var day7storeqty = new MSLabel("day7storeqty", VarModel(mainPage.validate.getweekdayLable(currentDate, -7)))
  artwmc.add(day7storeqty)

  var day1SalesTot: Float = _
  var day2SalesTot: Float = _
  var day3SalesTot: Float = _
  var day4SalesTot: Float = _
  var day5SalesTot: Float = _
  var day6SalesTot: Float = _
  var day7SalesTot: Float = _
  var sumOfTotalSales: Float = _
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
  
  var totalOfToal = new MSLabel("totalOfTotal", VarModel(checkZero(sumOfTotalSales)))
  artwmc.add(totalOfToal)
  

  /** Start of sales history table*/
  var ldv1 = new ListDataProvider[SQSalesInfoEntity](_salesHistoryEntityList)
  var artDataView = new DataView[SQSalesInfoEntity]("articleList", ldv1) {
    val serialVersionUID = 1L
    // add(new setTabFocusOnLoad())

    @Override
    def populateItem(item: Item[SQSalesInfoEntity]) {
      val wmcart1 = new AssortWMC("wmcart1", item)
      wmcart1.setOutputMarkupId(true)
      val salesInfoEntity = item.getModelObject()
      wmcart1.add(new MSLabel("salesType", VarModel(mainPage.getKeyVal(salesInfoEntity.salesType))))
      wmcart1.add(new MSLabel("day1sale", VarModel(checkZero(salesInfoEntity.sale_1))))
      wmcart1.add(new MSLabel("day2sale", VarModel(checkZero(salesInfoEntity.sale_2))))
      wmcart1.add(new MSLabel("day3sale", VarModel(checkZero(salesInfoEntity.sale_3))))
      wmcart1.add(new MSLabel("day4sale", VarModel(checkZero(salesInfoEntity.sale_4))))
      wmcart1.add(new MSLabel("day5sale", VarModel(checkZero(salesInfoEntity.sale_5))))
      wmcart1.add(new MSLabel("day6sale", VarModel(checkZero(salesInfoEntity.sale_6))))
      wmcart1.add(new MSLabel("day7sale", VarModel(checkZero(salesInfoEntity.sale_7))))
      wmcart1.add(new MSLabel("storeqtystock", VarModel(checkZero(salesInfoEntity.stock))))
      wmcart1.add(new MSLabel("DMSLnk", VarModel(checkZero(salesInfoEntity.DMS))))  
      wmcart1.add(new MSLabel("storeSalesLnk", VarModel(checkZero(salesInfoEntity.sales7DaysTot))))

      item add wmcart1
    } // end of populateItem
  } // end of sales history list DataView object
  // end of createDataView  
  artwmc.add(artDataView)
  artInfowmc.add(artwmc)

  /** Start of open orders Table*/
  ordSgWmc.add(MSAjaxLink("callSGOrdArtPanelLnk", (target: AjaxRequestTarget) => {
    showSGOrdArtModal(target, sgModal, _openOrderArtList)})(MSCompSettings(() => true, () => (sgNr != 0))).add(new MSLabel("sglink", VarModel(if(sgNr!=0)(sgNrLable + sgNr)else (sgNrLable + "")))))

  var ldv2 = new ListDataProvider[SQOpenOrderArticleEntity](_openOrderEntityList)
  var orderDataView = new DataView[SQOpenOrderArticleEntity]("orderList", ldv2) {
    val serialVersionUID = 1L
    @Override
    def populateItem(item: Item[SQOpenOrderArticleEntity]) {
      val wmcorder = new AssortWMC("wmcorder", item)
      wmcorder.setOutputMarkupId(true)
      val sqaEntity = item.getModelObject()
      wmcorder.add(new MSLabel("openorders", VarModel(if(sqaEntity.openOrders > 0f) sqaEntity.openOrders else (if(sqaEntity.OrdQty > 0f)sqaEntity.OrdQty else ""))))
      wmcorder.add(new MSLabel("openorddeldate", VarModel(toDisplayDateFormat(sqaEntity.deliveryDate))))
      wmcorder.add(new MSLabel("openorderqty", VarModel(if(sqaEntity.OrdQty > 0f) sqaEntity.OrdQty else "")).add(getColorCode(sqaEntity)))
      wmcorder.add(new MSLabel("openordno", VarModel(if (sqaEntity.orderNr != 0) sqaEntity.orderNr else "" )))
      wmcorder.add(new MSLabel("openordmetromail", VarModel(if (sqaEntity.promoId != 0) sqaEntity.promoId else "")))
      wmcorder.add(new MSLabel("skubdlnr", VarModel(if(sqaEntity.skuBdl == "0")"" else sqaEntity.skuBdl)))
   item add wmcorder
    } // end of populateItemroor
  } // end of open order list DataView object
  var pageSize=5
    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=mainPage.rootSession.getUserPreferedRowsInDB("StoreQtyArtDetailsPanel_1")
  if(userPreferedRows!=0)pageSize=userPreferedRows
  orderDataView.setItemsPerPage(pageSize)
  orderwmc.add(orderDataView)

  /** Adding the article list pager */
  var ordListPager = new MSPagingNavigatorWithSizeControl("pager1", orderDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
      /**  When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time. */
      mainPage.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
      c.setVisible(s)
    },"StoreQtyArtDetailsPanel_1") {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      target add orderwmc
    } //end of onAjaxEvent 
  }
  orderwmc.add(ordListPager)
  orderwmc.add(orderDataView)
  artInfowmc.add(orderwmc)
  
  /** Start of Move history Table*/
    if (moveHistoryEntity != null) {  
    //lastRecipe  
   var(dat1, qt1) = (mainPage.isMovieEnable) match {
    case true => (new MSLabel("date1", VarModel(toDisplayDateFormat(if(moveWSHistoryEntity.size > 0) moveWSHistoryEntity.head.lastRecipe._1  else null))), new MSLabel("qty1", VarModel(checkZero(if(moveWSHistoryEntity.size > 0 ) moveWSHistoryEntity.head.lastRecipe._2 else 0))))            
    case false => (new MSLabel("date1", VarModel(toDisplayDateFormat(moveHistoryEntity.lastRecipe._1))), new MSLabel("qty1", VarModel(checkZero(moveHistoryEntity.lastRecipe._2)))) 
    }
    //lastWOCorr
   var(dat2, qt2) = (mainPage.isMovieEnable) match {
    case true => (new MSLabel("date2", VarModel(toDisplayDateFormat(if(moveWSHistoryEntity.size > 0) moveWSHistoryEntity.head.lastWOCorr._1  else null))), new MSLabel("qty2", VarModel(checkZero(if(moveWSHistoryEntity.size > 0 ) moveWSHistoryEntity.head.lastWOCorr._2 else 0))))            
    case false => (new MSLabel("date2", VarModel(toDisplayDateFormat(moveHistoryEntity.lastWOCorr._1))), new MSLabel("qty2", VarModel(checkZero(moveHistoryEntity.lastWOCorr._2)))) 
    } 
    //lastStockCorr
    var(dat3, qt3) = (mainPage.isMovieEnable) match {
    case true => (new MSLabel("date3", VarModel(toDisplayDateFormat(if(moveWSHistoryEntity.size > 0) moveWSHistoryEntity.head.lastStockCorr._1  else null))), new MSLabel("qty3", VarModel(checkZero(if(moveWSHistoryEntity.size > 0 ) moveWSHistoryEntity.head.lastStockCorr._2 else 0))))            
    case false => (new MSLabel("date3", VarModel(toDisplayDateFormat(moveHistoryEntity.lastStockCorr._1))), new MSLabel("qty3", VarModel(checkZero(moveHistoryEntity.lastStockCorr._2)))) 
    } 
    //lastSales
   var(dat4, qt4) = (mainPage.isMovieEnable) match {
    case true => (new MSLabel("date4", VarModel(toDisplayDateFormat(if(moveWSHistoryEntity.size > 0) moveWSHistoryEntity.head.lastSales._1  else null))), new MSLabel("qty4", VarModel(checkZero(if(moveWSHistoryEntity.size > 0 ) moveWSHistoryEntity.head.lastSales._2 else 0))))            
    case false => (new MSLabel("date4", VarModel(toDisplayDateFormat(moveHistoryEntity.lastSales._1))), new MSLabel("qty4", VarModel(checkZero(moveHistoryEntity.lastSales._2)))) 
    } 
   
    movehistorywmc.add(dat1)
    movehistorywmc.add(qt1)
    movehistorywmc.add(dat2)
    movehistorywmc.add(qt2)
    movehistorywmc.add(dat3)
    movehistorywmc.add(qt3)
    movehistorywmc.add(dat4)
    movehistorywmc.add(qt4)
    dat1.setOutputMarkupId(true)
    qt1.setOutputMarkupId(true)
    dat2.setOutputMarkupId(true)
    qt2.setOutputMarkupId(true)
    dat3.setOutputMarkupId(true)
    qt3.setOutputMarkupId(true)
    dat4.setOutputMarkupId(true)
    qt4.setOutputMarkupId(true)
  }

  artInfowmc.add(movehistorywmc)
  
  var isShrinkageavailble = false
  if(mainPage.selFLEnty!=null){
  val isShrinkageStocavailble  = RootApp.shrinkageStocCheck(mainPage.selFLEnty.puar.toInt)
      val isShrinkagePriceavailble = RootApp.shrinkagePriceCheck(mainPage.selFLEnty.puar.toInt)
     isShrinkageavailble  = ((isShrinkageStocavailble!=null) || (isShrinkagePriceavailble!=null))
  }
       
      
  
   /** Start of shrinkage Table*/
    if (moveHistoryEntity != null) {
      var priceRed28Qty = new MSLabel("priceRed28Qty", VarModel(if(priceRed28Qtyy==0f) "" else checkZero(priceRed28Qtyy)))
      var priceRed28Value = new MSLabel("priceRed28Value", VarModel(if(priceRed28Valuee==0f) "" else checkZero(priceRed28Valuee)))
      var priceRed7Qty = new MSLabel("priceRed7Qty", VarModel(if(priceRed7Qtyy==0f) "" else checkZero(priceRed7Qtyy)))
      var priceRed7Value = new MSLabel("priceRed7Value", VarModel(if(priceRed7Valuee==0f) "" else checkZero(priceRed7Valuee)))
      var stockRed28Qty = new MSLabel("stockRed28Qty", VarModel(if(stockRed28Qtyy==0f) "" else checkZero(stockRed28Qtyy)))
      var stockRed28Value = new MSLabel("stockRed28Value", VarModel(if(stockRed28Valuee==0f) "" else checkZero(stockRed28Valuee)))
      var stockRed7Qty = new MSLabel("stockRed7Qty", VarModel(if(stockRed7Qtyy==0f) " " else checkZero(stockRed7Qtyy)))
      var stockRed7Value = new MSLabel("stockRed7Value", VarModel(if(stockRed7Valuee==0f) "" else checkZero(stockRed7Valuee)))
   
   
    shrinkagewmc.add(priceRed28Qty)
    shrinkagewmc.add(priceRed28Value)
    shrinkagewmc.add(priceRed7Qty)
    shrinkagewmc.add(priceRed7Value)
    shrinkagewmc.add(stockRed28Qty)
    shrinkagewmc.add(stockRed28Value)
    shrinkagewmc.add(stockRed7Qty)
    shrinkagewmc.add(stockRed7Value)
    priceRed28Qty.setOutputMarkupId(true)
    priceRed28Value.setOutputMarkupId(true)
    priceRed7Qty.setOutputMarkupId(true)
    priceRed7Value.setOutputMarkupId(true)
    stockRed28Qty.setOutputMarkupId(true)
    stockRed28Value.setOutputMarkupId(true)
    stockRed7Qty.setOutputMarkupId(true)
    stockRed7Value.setOutputMarkupId(true)
  }
  if(!isShrinkageavailble){
    shrinkagewmc.setVisible(false)
  }
  artInfowmc.add(shrinkagewmc)
  
   var currentYear = new MSLabel("currentYear", VarModel(if(currentYearr=="") "" else currentYearr))
  var totalQty = new MSLabel("totalQty", VarModel(if(TotalQtyy==0f) "" else checkZero(TotalQtyy)))
  var date1 = new MSLabel("date1", VarModel(if(Datee1=="") "" else Datee1))
  var qty1= new MSLabel("qty1", VarModel(if(Qtyy1==0f) "" else checkZero(Qtyy1)))
  var date2 = new MSLabel("date2", VarModel(if(Datee2=="") "" else Datee2))
  var qty2= new MSLabel("qty2", VarModel(if(Qtyy2==0f) "" else checkZero(Qtyy2)))
  var date3 = new MSLabel("date3", VarModel(if(Datee3=="") "" else Datee3))
  var qty3= new MSLabel("qty3", VarModel(if(Qtyy3==0f) "" else checkZero(Qtyy3)))
  var pastYear = new MSLabel("pastYear", VarModel(if(pastYearr=="") "" else pastYearr))
  var totalQtyPast = new MSLabel("totalQtyPast", VarModel(if(TotalQtyPastt==0f) "" else checkZero(TotalQtyPastt)))
  var date4 = new MSLabel("date4", VarModel(if(Datee4=="") "" else Datee4))
  var qty4= new MSLabel("qty4", VarModel(if(Qtyy4==0f) "" else checkZero(Qtyy4)))
  var date5 = new MSLabel("date5", VarModel(if(Datee5=="") "" else Datee5))
  var qty5= new MSLabel("qty5", VarModel(if(Qtyy5==0f) "" else checkZero(Qtyy5)))
  var date6 = new MSLabel("date6", VarModel(if(Datee6=="") "" else Datee6))
  var qty6= new MSLabel("qty6", VarModel(if(Qtyy6==0f) "" else checkZero(Qtyy6)))
  
  monthysaleshistorywmc.add(currentYear)
  monthysaleshistorywmc.add(totalQty)
  monthysaleshistorywmc.add(date1)
  monthysaleshistorywmc.add(qty1)
  monthysaleshistorywmc.add(date2)
  monthysaleshistorywmc.add(qty2)
  monthysaleshistorywmc.add(date3)
  monthysaleshistorywmc.add(qty3)
  monthysaleshistorywmc.add(pastYear)
  monthysaleshistorywmc.add(totalQtyPast)
  monthysaleshistorywmc.add(date4)
  monthysaleshistorywmc.add(qty4)
  monthysaleshistorywmc.add(date5)
  monthysaleshistorywmc.add(qty5)
  monthysaleshistorywmc.add(date6)
  monthysaleshistorywmc.add(qty6)
  currentYear.setOutputMarkupId(true)
  totalQty.setOutputMarkupId(true)
  date1.setOutputMarkupId(true)
  qty1.setOutputMarkupId(true)
  date2.setOutputMarkupId(true)
  qty2.setOutputMarkupId(true)
  date3.setOutputMarkupId(true)
  qty3.setOutputMarkupId(true)
  pastYear.setOutputMarkupId(true)
  totalQtyPast.setOutputMarkupId(true)
  date4.setOutputMarkupId(true)
  qty4.setOutputMarkupId(true)
  date5.setOutputMarkupId(true)
  qty5.setOutputMarkupId(true)
  date6.setOutputMarkupId(true)
  qty6.setOutputMarkupId(true)
  
  artInfowmc.add(monthysaleshistorywmc)
  
  /** Start of Promotion Table*/
  var ldv4 = new ListDataProvider[ArticlePromotionEntity](_artPromoEntityList)
  var promoListDataView = new DataView[ArticlePromotionEntity]("promoList", ldv4) {
    val serialVersionUID = 1L
    @Override
    def populateItem(item: Item[ArticlePromotionEntity]) {
      val wmcpromo = new AssortWMC("wmcpromo", item)
      wmcpromo.setOutputMarkupId(true)
      item add wmcpromo
      val sqaEntity = item.getModelObject()
      val promoColorCode = getColorAttModifier(sqaEntity)
      wmcpromo.add(new MSLabel("metromail", VarModel(sqaEntity.promotionId)).add(promoColorCode))
      wmcpromo.add(new MSLabel("promotype", VarModel(sqaEntity.promoType)).add(promoColorCode))
      wmcpromo.add(new MSLabel("budget", VarModel(checkZero(sqaEntity.budget))).add(promoColorCode))
      wmcpromo.add(new MSLabel("rembudget", VarModel(sqaEntity.remBudget)).add(promoColorCode))
      wmcpromo.add(new MSLabel("validfrom", VarModel(toDisplayDateFormat(sqaEntity.validFrom))).add(promoColorCode))
      wmcpromo.add(new MSLabel("validto", VarModel(toDisplayDateFormat(sqaEntity.validTo))).add(promoColorCode))
      wmcpromo.add(new MSLabel("sales", VarModel(checkZero(sqaEntity.abgang))).add(promoColorCode))
      wmcpromo.add(new MSLabel("salesprice", VarModel(sqaEntity.salesPrice)).add(promoColorCode))
      wmcpromo.add(new MSLabel("psp", VarModel(sqaEntity.promotionPrice)).add(promoColorCode))
      item add wmcpromo
    } // end of populateItem
  } // end of Promo List DataView object
  var pageSizes=7
    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRowscount=mainPage.rootSession.getUserPreferedRowsInDB("StoreQtyArtDetailsPanel_2")
  if(userPreferedRowscount!=0)pageSizes=userPreferedRowscount
  promoListDataView.setItemsPerPage(pageSizes)
  promowmc.add(promoListDataView)
  
  /**
   * Green: promo is valid in future
   * Red: Currently valid promo
   * Black: promo's which were expired
   * */
  def getColorAttModifier(sqaEntity:ArticlePromotionEntity)={
    if(DateUtil.isFutureDate(sqaEntity.validFrom))
      getGreenAttModifier
    else if(DateUtil.today.getTime() >= sqaEntity.validFrom.getTime() && DateUtil.today.getTime() <= sqaEntity.validTo.getTime())
      getRedAttModifier
    else getBlackAttModifier
  }

  /** Adding the article list pager */

  var artListPager = new MSPagingNavigatorWithSizeControl("pager", promoListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) => {
      /*  When the user changes his preferences in the column selector then capture his preferences and store in map.  
      To re render the screen with same columns when user launches the screen next time. */
      mainPage.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
      c.setVisible(s)
    },"StoreQtyArtDetailsPanel_2") {

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      // doInitialize
      target add promowmc
    } //end of onAjaxEvent 
  }
  promowmc.add(artListPager)
  artInfowmc.add(promowmc)

  /** Start of Additional info table */
  if (addlInfoEntity != null) {
    var commsuppWmc = new WebMarkupContainer("commsuppWmc") {
      override protected def onConfigure() = {
        setVisibilityAllowed(isRowVisabile("commsuppWmc"))
      }
    }
    commsuppWmc.setOutputMarkupId(true)

    var orddaysWmc = new WebMarkupContainer("orddaysWmc") {
      override protected def onConfigure() = {
        setVisibilityAllowed(isRowVisabile("orddaysWmc"))
      }
    }
    orddaysWmc.setOutputMarkupId(true)
    var ldtimeWmc = new WebMarkupContainer("ldtimeWmc") {
      override protected def onConfigure() = {
        setVisibilityAllowed(isRowVisabile("ldtimeWmc"))
      }
    }
    ldtimeWmc.setOutputMarkupId(true)
    var deldaysWmc = new WebMarkupContainer("deldaysWmc") {
      override protected def onConfigure() = {
        setVisibilityAllowed(isRowVisabile("deldaysWmc"))
      }
    }
    deldaysWmc.setOutputMarkupId(true)
    var nxtorddayWmc = new WebMarkupContainer("nxtorddayWmc") {
      override protected def onConfigure() = {
        setVisibilityAllowed(isRowVisabile("nxtorddayWmc"))
      }
    }
    nxtorddayWmc.setOutputMarkupId(true)
    var nxtdeldateWmc = new WebMarkupContainer("nxtdeldateWmc") {
      override protected def onConfigure() = {
        setVisibilityAllowed(isRowVisabile("nxtdeldateWmc"))
      }
    }
    nxtdeldateWmc.setOutputMarkupId(true)
    var overNxtOrdDateWmc = new WebMarkupContainer("overnxtorddayWmc") {
      override protected def onConfigure() = {
        setVisibilityAllowed(isRowVisabile("overnxtorddayWmc"))
      }
    }
    overNxtOrdDateWmc.setOutputMarkupId(true)
    var overNxtDelDateWmc = new WebMarkupContainer("overnxtdeldateWmc") {
      override protected def onConfigure() = {
        setVisibilityAllowed(isRowVisabile("overnxtdeldateWmc"))
      }
    }
    overNxtDelDateWmc.setOutputMarkupId(true)

    var commsupp = new MSLabel("commsupp", VarModel(if(addlInfoEntity.suppNr != null && addlInfoEntity.suppNr != "0")addlInfoEntity.suppNr+" "+ addlInfoEntity.suppName else ""))
    var orddays = new MSLabel("orddays", VarModel(addlInfoEntity.orderDays))
    var ldtime = new MSLabel("ldtime", VarModel(if(addlInfoEntity.leadTime != 0)addlInfoEntity.leadTime else ""))
    var deldays = new MSLabel("deldays", VarModel(addlInfoEntity.delivaryDays))
    def isNextOrdDayToday = DateUtil.isSameDay(DateUtil.today, addlInfoEntity.nextOrderDay)
    def isOverNextOrdDayToday = DateUtil.isSameDay(DateUtil.today, addlInfoEntity.overNextOrderDay)
    var nxtOrdDate = new MSLabel("nxtordday", VarModel(if(isNextOrdDayToday) "" else toDisplayDateFormat(addlInfoEntity.nextOrderDay)))
    //var nxtDelDate = new MSLabel("nxtdeldate", VarModel(toDisplayDateFormat(addlInfoEntity.nextDeliveryDate)))
    var nxtDelDate = new MSLabel("nxtdeldate", VarModel(if(isNextOrdDayToday) "" else (if(addlInfoEntity.nextDeliveryDate!=null && addlInfoEntity.nextDeliveryDate2!=null) toDisplayDateFormat(addlInfoEntity.nextDeliveryDate)+" / "+toDisplayDateFormat(addlInfoEntity.nextDeliveryDate2) else toDisplayDateFormat(addlInfoEntity.nextDeliveryDate))))
    var overNxtOrdDate = new MSLabel("overnxtordday", VarModel(if(isOverNextOrdDayToday) "" else toDisplayDateFormat(addlInfoEntity.overNextOrderDay)))
    //var overNxtDelDate = new MSLabel("overnxtdeldate", VarModel(toDisplayDateFormat(addlInfoEntity.overNextDeliveryDate)))
    var overNxtDelDate = new MSLabel("overnxtdeldate", VarModel(if(isOverNextOrdDayToday) "" else (if(addlInfoEntity.overNextDeliveryDate!=null && addlInfoEntity.overNextDeliveryDate2!=null) toDisplayDateFormat(addlInfoEntity.overNextDeliveryDate)+" / "+toDisplayDateFormat(addlInfoEntity.overNextDeliveryDate2) else toDisplayDateFormat(addlInfoEntity.overNextDeliveryDate))))
   
    commsuppWmc.add(commsupp)
    orddaysWmc.add(orddays)
    ldtimeWmc.add(ldtime)
    deldaysWmc.add(deldays)
    nxtorddayWmc.add(nxtOrdDate)
    nxtdeldateWmc.add(nxtDelDate)
    overNxtOrdDateWmc.add(overNxtOrdDate)
    overNxtDelDateWmc.add(overNxtDelDate)
    orderInfowmc.add(commsuppWmc)
    orderInfowmc.add(orddaysWmc)
    orderInfowmc.add(ldtimeWmc)
    orderInfowmc.add(deldaysWmc)
    orderInfowmc.add(nxtorddayWmc)
    orderInfowmc.add(nxtdeldateWmc)
    orderInfowmc.add(overNxtOrdDateWmc)
    orderInfowmc.add(overNxtDelDateWmc)
  }
  artInfowmc.add(orderInfowmc)
  
 val startOfDayStock = new MSLabel("startofdayStock", VarModel(stock))
 val avialableBefore = new MSLabel("systemStock", VarModel(if(stockSummaryEntity != null) stockSummaryEntity.systemStock else ""))
 val reservation = new MSLabel("reservation", VarModel(if(stockSummaryEntity != null) stockSummaryEntity.reservation else "")) 
 val blockedStock = new MSLabel("blockedStock", VarModel(if(stockSummaryEntity != null) stockSummaryEntity.blockedStock else "")) 
 val markDownStock = new MSLabel("markdownStock", VarModel(if(stockSummaryEntity != null) stockSummaryEntity.markDownStock else ""))
 val finalAvailableStock = new MSLabel("finalavailableStock", VarModel(if(stockSummaryEntity != null) (stockSummaryEntity.availableStock) else "")) 
    
  stockDetailswmc.add(startOfDayStock)
  stockDetailswmc.add(blockedStock)
  stockDetailswmc.add(finalAvailableStock)
  stockDetailswmc.add(reservation)
  stockDetailswmc.add(avialableBefore)
  stockDetailswmc.add(markDownStock)
  
  if(mainPage.isMovieEnable) stockDetailswmc.setVisible(true) else stockDetailswmc.setVisible(false)
  
  artInfowmc.add(stockDetailswmc)
  
  
 val blockingCode = new MSLabel("blockingCode", VarModel(if(selectedArticle!= null &&selectedArticle.getbcCode==2 )selectedArticle.getbcCode else "0"))
 val procCode = new MSLabel("procCode", VarModel(if(selectedArticle!= null)selectedArticle.getprocCode))
 val exprieDays = new MSLabel("exprieDays", VarModel(if(!expDays.isEmpty() && expDays !=null) expDays else ""))   
 val cfaNumber =  new MSLabel("CFA",  VarModel(if(selectedArticle != null && selectedArticle.getCfaNumber != 0 && cfaCheck) selectedArticle.getCfaNumber else ""))
 
  articeStatuswmc.add(blockingCode)
  articeStatuswmc.add(procCode)
  articeStatuswmc.add(exprieDays)
  articeStatuswmc.add(cfaNumber)
  
 artInfowmc.add(articeStatuswmc)

  /**
   * SG Art Info modal window
   */
  def showSGArtInfoModal(target: AjaxRequestTarget, modal: ModalWindow, sqae: ListBuffer[SQSalesInfoEntity]) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val modalpanel = new StoreQtySGArticlePanel(modal, modal.getContentId, sqae.filter(ele => (ele.salesType.equals(RootAppConstants.STANDARD_SALES) || ele.salesType.equals(RootAppConstants.PROMOTION_SALES))), mainPage)
    modal.setContent(modalpanel)
    modal.setTitle("S/G Sales info")
    modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    modal.setAutoSize(true)
    modal.show(target)
  } //SG Art Info modal window 

  /**
   * SG 15 Days Art Info modal window
   */
  def show15DaysArtInfoModal(target: AjaxRequestTarget, modal: ModalWindow, sqae: ListBuffer[SQSalesInfoEntity]) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val modalpanel = new StoreQty15DaysSGArtPanel(modal, modal.getContentId, sqae, _salesHistoryArtList, mainPage)
    modal.setContent(modalpanel)
    modal.setTitle("Sales Info")
    modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    modal.setAutoSize(true)
    modal.show(target)
  } //SG Art Info modal window 

  /**
   * SG Order Art window
   */
  def showSGOrdArtModal(target: AjaxRequestTarget, modal: ModalWindow, sgordartenty: ListBuffer[SQOpenOrderArticleEntity]) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    val modalpanel = new StoreQtySGOrdArtDetailsPanel(modal, modal.getContentId, sgordartenty)
    modal.setContent(modalpanel)
    modal.setTitle("S/G Order Art Details")
    modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
      def onClose(target: AjaxRequestTarget) = {}
    })
    modal.setAutoSize(true)
    modal.show(target)
  } //end of SG Order Art window 
  
  /** Set the font color based on the orders */
  def getColorCode(entity:SQOpenOrderArticleEntity)={
    entity.colorCode  match {
      case "R" => getRedAttModifier
      case  "G" => getGreenAttModifier
      case "P"  => getPurpleAttModifier
      case _ => getBlackAttModifier
    }
  }
  
  /**
   * To set the purple color font.
   */
  def getPurpleAttModifier(): AttributeModifier = {
    var style = "color:Purple;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getBlackAttModifier

  /**
   * To set the black color font.
   */
  def getBlackAttModifier(): AttributeModifier = {
    var style = "color:black;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getBlackAttModifier

  /**
   * To set the red color font.
   */
  def getRedAttModifier(): AttributeModifier = {
    var style = "color:red;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getRedAttModifier
  /**
   * To set the Green color font.
   */
  def getGreenAttModifier(): AttributeModifier = {
    var style = "color:green;"
    return new AttributeModifier("style", new Model[String](style))
  } //end of getRedAttModifier
  
  
  
 /** Method to calculate total sum of sales(except sell out(4) and Non Sell out(3) sales) on daily bases on sg level, sg level total stock value and last sales field in move history block */
  
  def setSalesSumValue() {
    sgDay1Tot = _salesHistoryArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_1)
    sgDay2Tot = _salesHistoryArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_2)
    sgDay3Tot = _salesHistoryArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_3)
    sgDay4Tot = _salesHistoryArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_4)
    sgDay5Tot = _salesHistoryArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_5)
    sgDay6Tot = _salesHistoryArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_6)
    sgDay7Tot = _salesHistoryArtList.filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_7)
    //sgStockTot = sgDay1Tot + sgDay2Tot + sgDay3Tot + sgDay4Tot + sgDay5Tot + sgDay6Tot + sgDay7Tot
    sgStockTot = moveHistoryEntity.stock
    val getShrinkagevalue = RootApp.getShrinkage(selectedArticle.artNr,selectedArticle.varNr,selectedArticle.gebiNr,mainPage.selFLEnty.puar.toInt,mainPage.selFLEnty.storeHierLfd.toInt)
    priceRed28Valuee = getShrinkagevalue._1
    priceRed7Valuee = getShrinkagevalue._2
    stockRed28Qtyy = getShrinkagevalue._3
    stockRed28Valuee = getShrinkagevalue._4
    stockRed7Qtyy = getShrinkagevalue._5
    stockRed7Valuee = getShrinkagevalue._6
    val getDatesMonthlysales = RootApp.getDatesMonthlysalesHistory
         currentYearr = getDatesMonthlysales._1
         Datee1 = getDatesMonthlysales._2.grouped(4).mkString("-")
         Datee2 = getDatesMonthlysales._3.grouped(4).mkString("-")
         Datee3 = getDatesMonthlysales._4.grouped(4).mkString("-")
         pastYearr = getDatesMonthlysales._5.grouped(4).mkString("-")
         Datee4 = getDatesMonthlysales._6.grouped(4).mkString("-")
         Datee5 = getDatesMonthlysales._7.grouped(4).mkString("-")
         Datee6 = getDatesMonthlysales._8.grouped(4).mkString("-")
    val getMonthlysales = RootApp.getMonthlysalesHistory(selectedArticle.artNr,selectedArticle.varNr,selectedArticle.gebiNr,mainPage.selFLEnty.puar.toInt,mainPage.selFLEnty.storeHierLfd.toInt)
         TotalQtyy = getMonthlysales._1
         Qtyy1 = getMonthlysales._2
         Qtyy2 = getMonthlysales._3
         Qtyy3 = getMonthlysales._4
         TotalQtyPastt = getMonthlysales._5
         Qtyy4 = getMonthlysales._6
         Qtyy5 = getMonthlysales._7
         Qtyy6 = getMonthlysales._8
    sgStockTotSales = sgDay1Tot + sgDay2Tot + sgDay3Tot + sgDay4Tot + sgDay5Tot + sgDay6Tot + sgDay7Tot
    moveHistoryEntity.lastSales = (null, 0f)
    var qtp = 0f
    day1SalesTot = {
       qtp = _salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_1)
      if (qtp > 0) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -1), qtp)
      qtp
    }
    day2SalesTot = {
       qtp = _salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_2)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -2), qtp)
      qtp
    }
    day3SalesTot = {
       qtp = _salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_3)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -3), qtp)
      qtp
    }
    day4SalesTot = {
       qtp = _salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_4)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -4), qtp)
      qtp
    }
    day5SalesTot = {
       qtp =_salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_5)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -5), qtp)
      qtp
    }
    day6SalesTot = {
       qtp = _salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_6)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -6), qtp)
      qtp
    }
    day7SalesTot = {
      qtp= _salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_7)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -7), qtp)
      qtp
    }
    sumOfTotalSales =
    {
      qtp = day1SalesTot + day2SalesTot + day3SalesTot + day4SalesTot + day5SalesTot + day6SalesTot + day7SalesTot
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -7), qtp)
      qtp
    }
      // To find the last sale value from last fifteen days.
      qtp =_salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_8)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -8), qtp)
      qtp =_salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_9)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -9), qtp)
      qtp = _salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_10)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -10), qtp)
      qtp =_salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_11)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -11), qtp)
      qtp = _salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_12)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -12), qtp)
      qtp = _salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_13)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -13), qtp)
      qtp =_salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_14)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -14), qtp)
      qtp =_salesHistoryArtList.filter(_.avg == selectedArticle.avg).filter(_.salesTypeNumber!=4).filter(_.salesTypeNumber!=3).foldLeft(0f)(_ + _.sale_15)
      if (qtp > 0 && moveHistoryEntity.lastSales._1 == null) moveHistoryEntity.lastSales = (DateUtil.getShiftedDay(currentDate, -15), qtp)
      
    
  }
 
  
 
  /** To set row wmc visibility based on Admin pref from General parameters screen */
  def isRowVisabile(id: String) = {
    var isVisible = true
    val className= "StoreQtyArtDetailsPanel"
    //println(this.getClass.getEnclosingClass.getSimpleName)
    if (RootApp.adminPrefRowSelMap.containsKey(className)) {
      if (RootApp.adminPrefRowSelMap.get(className).containsKey(id)) isVisible = RootApp.adminPrefRowSelMap.get(className).get(id)
    }
    isVisible
  }

  /** To set empty value to the zeros */

  def checkZero(value: Float) = {
    if (value == 0) "" else UFMUtils.Round(value, 2)
  }
  
   def loadHistEntityLst(enty: StoreQtyArticleEntity) = {
    var temLst: ListBuffer[SQSalesInfoEntity] = new ListBuffer()
    if(enty.salesInfoList.isEmpty){
      temLst.+=( new SQSalesInfoEntity(enty.artNr, enty.varNr, enty.gebiNr, enty.sortGrpNr, "STANDARD_SALES", 1))
          temLst.+=(new SQSalesInfoEntity(enty.artNr, enty.varNr, enty.gebiNr, enty.sortGrpNr, "PROMOTION_SALES", 2))
          temLst.+=(new SQSalesInfoEntity(enty.artNr, enty.varNr, enty.gebiNr, enty.sortGrpNr, "MON_SELL_OUT_SALES", 3))
          temLst.+=( new SQSalesInfoEntity(enty.artNr, enty.varNr, enty.gebiNr, enty.sortGrpNr, "SELL_OUT_SALES", 4))
          temLst.+=( new SQSalesInfoEntity(enty.artNr, enty.varNr, enty.gebiNr, enty.sortGrpNr, "DEPO_TRANSFER_SALES", 5))
    }else  temLst.++=(enty.salesInfoList)
    (isRowVisabile("monsellout") match {case false => temLst = (temLst.filterNot { x => (x.salesType.equals(RootAppConstants.MON_SELL_OUT_SALES)) }); case true  => })
    (isRowVisabile("sellout") match {case false => temLst = (temLst.filterNot { x => (x.salesType.equals(RootAppConstants.SELL_OUT_SALES)) }); case true  => })
    temLst

  }
   def toDisplayDateFormat(dt:Date)={if(dt != null) RootApp.dateFormat.format(dt) else ""   }

  def adlInfoSalesInfoList(salesLst: ListBuffer[SQSalesInfoEntity]) = {
    if (!salesLst.isEmpty) {
      try {
        if (hmFilterdArtMD.isEmpty) hmFilterdArtMD = RootApp.proxyMD.getArticleInfoMap()
      } catch {
        case e: Exception => {
          throw new Exception("  In memory data not loaded.Please contact Administrator...")
        }
      }
      if (hmFilterdArtMD.contains(salesLst.head.avg)) {
        val artEnty = hmFilterdArtMD.get(salesLst.head.avg).get
        salesLst.foreach(salesEntity => { salesEntity.artDesc = artEnty.articleDescription; salesEntity.varDesc = artEnty.varDescription; salesEntity.subSysNr = artEnty.subSysNr })
      }

    }
  }

}