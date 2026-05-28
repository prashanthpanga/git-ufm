package net.metrosystems.ufm.orderinfo.comp

import java.sql.Connection
import java.util.Date

import scala.collection.JavaConversions._
import scala.collection.JavaConversions.bufferAsJavaList
import scala.collection.mutable.LinkedHashMap
import scala.collection.mutable.ListBuffer

import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.ajax.AjaxEventBehavior
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.AjaxLink
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.RepeatingView
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.markup.repeater.data.ListDataProvider

import net.metrosystems.base.web.RootApp
import net.metrosystems.base.web.behavior.TableClickSelectionBehavior
import net.metrosystems.base.web.behavior.TableHighlightBehavior
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.component.wmc.MSWebMarkupContainer
import net.metrosystems.base.web.component.wmc.RowWMC
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.ufm.orderinfo.OrderInfoScreen
import net.metrosystems.ufm.orderinfo.entity.OrderInfoEntity
import net.metrosystems.ufm.orderinfo.entity.OrderInfoEntity
import net.metrosystems.ufm.orderinfo.entity.OrderInfoEntity

class OrderInfoPanel(id: String, masterList: ListBuffer[OrderInfoEntity], dsdlist: ListBuffer[OrderInfoEntity], showAllOrders: String, filteredStores: Array[String], ms: OrderInfoScreen) extends Panel(id) {

  var tempList = ListBuffer[OrderInfoEntity]()
  var selectedStoresOrders = ListBuffer[OrderInfoEntity]()
  if (!filteredStores.isEmpty) {
    selectedStoresOrders.++=(masterList.filter(ele => filteredStores.contains(ele.Hid.toString())))
  }
  
  var nonDisributedOrders: ListBuffer[OrderInfoEntity]= new ListBuffer()
  if (!masterList.isEmpty) {
    nonDisributedOrders.appendAll(masterList.filter { ele => (ele.Hid == 0)}) //UFM-883
  }
  
  var allStoresOrders = masterList.groupBy { ele => (ele.orderNr, ele.artNr, ele.varNr, ele.gebiNr) }

  var porderswithArt = selectedStoresOrders.groupBy { ele => (ele.orderNr, ele.artNr, ele.varNr, ele.gebiNr) }
  
  var nonDisributedOrderswithArt = nonDisributedOrders.groupBy { ele => (ele.orderNr, ele.artNr, ele.varNr, ele.gebiNr)}

  var nonDsdOrders = ListBuffer[OrderInfoEntity]()
  porderswithArt.keySet.foreach {
    ele =>
      {
        nonDsdOrders.+=(porderswithArt.get(ele).get.head)
      }
  }
   var selectedStoresDsdOrders = ListBuffer[OrderInfoEntity]()
  if (!filteredStores.isEmpty) {
    selectedStoresDsdOrders.++=(dsdlist.filter(ele => filteredStores.contains(ele.Hid.toString())))
  }
  var totalOrders = ListBuffer[OrderInfoEntity]()
  if (!selectedStoresDsdOrders.isEmpty){
    totalOrders = nonDsdOrders ++ selectedStoresDsdOrders ++ nonDisributedOrders
  }else
  {
    totalOrders = nonDsdOrders ++ dsdlist ++ nonDisributedOrders
  }
  
  /*adding artical description in totalOrders list*/
  var articleMD = new scala.collection.immutable.HashMap[ArtVarGeb, ArticleInfoEntity]
  /* Get the In Memory Article Information */
  if (!totalOrders.isEmpty) {
    articleMD = RootApp.proxyMD.getArticleInfoMap(totalOrders.map(_.delDate).max)
    /*set the additional  article information */

    totalOrders.foreach(artEle => {
      if (articleMD.contains(artEle.avg)) {
        artEle.description_=(articleMD.get(artEle.avg).get.articleDescription)
        artEle.varDescription_=(articleMD.get(artEle.avg).get.varDescription)
      }
    });
  }

  // Size of the page in page navigator for article list data view 
  var pageSize = 20

  var selectedRow = 0

  val form = new Form("form")
  this add (form)
  form.setOutputMarkupId(true)

  val mainwmc = new WebMarkupContainer("wmc")

  mainwmc.setOutputMarkupId(true)
  mainwmc.setOutputMarkupPlaceholderTag(true)
  form.add(mainwmc)
  var linkMap = LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]();

  mainwmc add createIndicatingAjaxLink("artnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varnoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("bundleNoLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("subsysNumberLink", linkMap)
  mainwmc add createIndicatingAjaxLink("artDesLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("varDescriptionLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("artBucLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("supplierNrLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("dcLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("orderNrLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("orderDayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("delDayLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("orderAmountLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("HidLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("giQtyLnk", linkMap)
  mainwmc add createIndicatingAjaxLink("ordTypeLnk", linkMap)

  def createIndicatingAjaxLink(id: String, linkMap: LinkedHashMap[String, MSIndicatingAjaxLink[String] with java.io.Serializable]) = {
    /**
     * The ascendingSort variable stores the sorting order and switches to the other value after a
     * sorting has been done.
     */
    var ascendingSort = true

    // A new Link is being created with the sorting mechanism inside the onClick method 
    val msiAjaxLink = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {

        /** Clear and append the existing mainPage list to temp list*/
        tempList.clear(); tempList.appendAll(totalOrders); totalOrders.clear()

        /** Sorting shall be done for any of the other columns First clear the current list*/

        var sortingAlg = this.getId() match {
          /*artNR number sorting*/
          case ("artnoLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.artNr < a2.artNr) true else false
          case ("artnoLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.artNr > a2.artNr) true else false
          /*var number sorting*/
          case ("varnoLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.varNr < a2.varNr) true else false
          case ("varnoLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.varNr > a2.varNr) true else false
          /*gebiNr number sorting*/
          case ("bundleNoLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.gebiNr < a2.gebiNr) true else false
          case ("bundleNoLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.gebiNr > a2.gebiNr) true else false
          /*Subsys_nr number sorting*/
          case ("subsysNumberLink") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.Subsys_nr < a2.Subsys_nr) true else false
          case ("subsysNumberLink") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.Subsys_nr > a2.Subsys_nr) true else false
          /*art description number sorting*/
          case ("artDesLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.description < a2.description) true else false
          case ("artDesLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.description > a2.description) true else false
          /*var description number sorting*/
          case ("varDescriptionLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.varDescription < a2.varDescription) true else false
          case ("varDescriptionLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.varDescription > a2.varDescription) true else false

          /*art BUC number sorting*/
          case ("artBucLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.buc < a2.buc) true else false
          case ("artBucLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.buc > a2.buc) true else false
          /*supplier number sorting*/
          case ("supplierNrLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.supplier < a2.supplier) true else false
          case ("supplierNrLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.supplier > a2.supplier) true else false
          /*DC sorting*/
          case ("dcLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.dc < a2.dc) true else false
          case ("dcLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.dc > a2.dc) true else false

          /*order number sorting*/
          case ("orderNrLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.orderNr < a2.orderNr) true else false
          case ("orderNrLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.orderNr > a2.orderNr) true else false

          /*order day sorting*/
          case ("orderDayLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => a1.orderDay.after(a2.orderDay)
          case ("orderDayLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => a2.orderDay.after(a1.orderDay)
          /*del day sorting*/
          case ("delDayLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => a1.delDate.after(a2.delDate)
          case ("delDayLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => a2.delDate.after(a1.delDate)
          /*order Amount sorting*/
          case ("orderAmountLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.amout < a2.amout) true else false
          case ("orderAmountLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.amout > a2.amout) true else false
          /*order number sorting*/
          case ("HidLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.Hid < a2.Hid) true else false
          case ("HidLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.Hid > a2.Hid) true else false
          /*GI Qty sorting*/
          case ("giQtyLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.giQty < a2.giQty) true else false
          case ("giQtyLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.giQty > a2.giQty) true else false
          /*order type sorting*/
          case ("ordTypeLnk") if ascendingSort => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.poOrderTyp < a2.poOrderTyp) true else false
          case ("ordTypeLnk") => (a1: OrderInfoEntity, a2: OrderInfoEntity) => if (a1.poOrderTyp > a2.poOrderTyp) true else false

          case _ => (a1: OrderInfoEntity, a2: OrderInfoEntity) => true
        } //end of match

        //switch sorting order so that next time sorting will be done the other way round 
        ascendingSort = !ascendingSort
        totalOrders.appendAll(tempList.sortWith(sortingAlg))

        // tell the AJAX request target to render the container anew 
        target.add(mainwmc)
        target.appendJavaScript("$('input[tabindex=1]').select();")
      } //end of onClick
    } //end of MSIndicatingAjaxLink

    //to set user preferred column in panel 
    ms.rootSession.setUserPreferedColInPanel(msiAjaxLink, id, this)

    msiAjaxLink.setOutputMarkupId(true)
    linkMap += (id -> msiAjaxLink)
    msiAjaxLink
  } //end of createIndicatingAjaxLink

  // To create the article list data view 
  var ldv = new ListDataProvider[OrderInfoEntity](totalOrders)

  var artListDataView = new DataView[OrderInfoEntity]("parentTable", ldv) {
    val serialVersionUID = 1L
    @Override
    def populateItem(item: Item[OrderInfoEntity]) {
      //Reassign the page size, if user changes the page size 
      var isPageChanged = false

      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        isPageChanged = true
        pageSize = itemsPerPage.toInt
      } //end of page size change check.

      item.add(new AjaxEventBehavior("onclick") {
        def onEvent(target: AjaxRequestTarget) {
          selectedRow = item.getIndex() + 1
        }
      })

      /**
       * This WebMarkupContainer will hold a master record and all of the detail records
       * this is necessary if one needs to do something which shall effect a master record
       * and all its detail records e.g. even/odd colorscheme
       */
      val wmc = new RowWMC("RowWmc", item)
      wmc.setOutputMarkupId(true)
      item add wmc
      val dcRV = new RepeatingView("OrderRowWmc")
      dcRV.setOutputMarkupId(true)
      dcRV.setOutputMarkupPlaceholderTag(true)

      val orderEntity = item.getModelObject()

      if (!porderswithArt.isEmpty) {
        if (!porderswithArt.get(orderEntity.orderNr, orderEntity.artNr, orderEntity.varNr, orderEntity.gebiNr).isEmpty) {
          porderswithArt.get(orderEntity.orderNr, orderEntity.artNr, orderEntity.varNr, orderEntity.gebiNr).get.foreach { ele => generateDcRows(ele, item, dcRV, wmc) }
        }

      }

      item add dcRV
      var isEditEnable = false

      /**
       * Creating columns for the master record in the article table.
       * dummy columns are necessary, as some columns will have no values in the master record,
       * but it is needed to be able to hide and show the columns.
       */
      wmc.add(new MSLabel("artno", VarModel((orderEntity.artNr))).setVisible(linkMap.get("artnoLnk").get.isVisible))
      wmc.add(new MSLabel("varno", VarModel((orderEntity.varNr))).setVisible(linkMap.get("varnoLnk").get.isVisible))
      wmc.add(new MSLabel("bundleNo", VarModel((orderEntity.gebiNr))).setVisible(linkMap.get("bundleNoLnk").get.isVisible))
      wmc.add(new MSLabel("artDes", VarModel((orderEntity.description))).setVisible(linkMap.get("artDesLnk").get.isVisible))
      wmc.add(new MSLabel("varDes", VarModel((orderEntity.varDescription))).setVisible(linkMap.get("varDescriptionLnk").get.isVisible))
      wmc.add(new MSLabel("artBuc", VarModel((orderEntity.buc))).setVisible(linkMap.get("artBucLnk").get.isVisible))
      wmc.add(new MSLabel("subsysNumber", VarModel((orderEntity.Subsys_nr))).setVisible(linkMap.get("subsysNumberLink").get.isVisible))
      wmc.add(new MSLabel("supplierNr", VarModel((orderEntity.supplier))).setVisible(linkMap.get("supplierNrLnk").get.isVisible))
      var DCvisibility = if (!porderswithArt.isEmpty) {
        if (!porderswithArt.get(orderEntity.orderNr, orderEntity.artNr, orderEntity.varNr, orderEntity.gebiNr).isEmpty ||(!nonDisributedOrderswithArt.get(orderEntity.orderNr, orderEntity.artNr, orderEntity.varNr, orderEntity.gebiNr).isEmpty)) {
          orderEntity.dc
        } else orderEntity.supplier
      } else orderEntity.supplier
      wmc.add(new MSLabel("DCInfo", VarModel((DCvisibility))).setVisible(linkMap.get("dcLnk").get.isVisible))
      if (!porderswithArt.isEmpty) {
        if (!porderswithArt.get(orderEntity.orderNr, orderEntity.artNr, orderEntity.varNr, orderEntity.gebiNr).isEmpty) {
          wmc.add(MSAjaxLink("callOrderLink",
            (target: AjaxRequestTarget) => {
              target.appendJavaScript("if ($('." + orderEntity.orderNr + orderEntity.artNr + orderEntity.varNr + orderEntity.gebiNr + "').hasClass('showAllOrders')){$('." + orderEntity.orderNr + orderEntity.artNr + orderEntity.varNr + orderEntity.gebiNr + "').removeClass('showAllOrders');$('." + orderEntity.orderNr + orderEntity.artNr + orderEntity.varNr + orderEntity.gebiNr + "').addClass('dontShowAllOrders');}else{$('." + orderEntity.orderNr + orderEntity.artNr + orderEntity.varNr + orderEntity.gebiNr + "').removeClass('dontShowAllOrders');$('." + orderEntity.orderNr + orderEntity.artNr + orderEntity.varNr + orderEntity.gebiNr + "').addClass('showAllOrders');}")
            }).add(new MSLabel("orderNr", VarModel((orderEntity.orderNr))).setVisible(linkMap.get("orderNrLnk").get.isVisible)))
          wmc.add(new MSLabel("dsdOrderNr", VarModel((""))).setVisible(linkMap.get("orderNrLnk").get.isVisible))
        } else {
          wmc.add(MSAjaxLink("callOrderLink",
            (target: AjaxRequestTarget) => {}).add(new MSLabel("orderNr", VarModel((""))).setVisible(linkMap.get("orderNrLnk").get.isVisible)))
          wmc.add(new MSLabel("dsdOrderNr", VarModel((orderEntity.orderNr))).setVisible(linkMap.get("orderNrLnk").get.isVisible))
        }
      } else {
        wmc.add(MSAjaxLink("callOrderLink",
          (target: AjaxRequestTarget) => {}).add(new MSLabel("orderNr", VarModel((""))).setVisible(linkMap.get("orderNrLnk").get.isVisible)))
        wmc.add(new MSLabel("dsdOrderNr", VarModel((orderEntity.orderNr))).setVisible(linkMap.get("orderNrLnk").get.isVisible))
      }
      wmc.add(new MSLabel("orderDay", VarModel((RootApp.dateFormat format orderEntity.poOrderDay))).setVisible(linkMap.get("orderDayLnk").get.isVisible))
      wmc.add(new MSLabel("delDay", VarModel((RootApp.dateFormat format orderEntity.dcDelDate))).setVisible(linkMap.get("delDayLnk").get.isVisible))
      var sidorder = if (!porderswithArt.isEmpty) {
        if (!porderswithArt.get(orderEntity.orderNr, orderEntity.artNr, orderEntity.varNr, orderEntity.gebiNr).isEmpty) {
          ""
        } else orderEntity.storeId
      } else orderEntity.storeId
      wmc.add(new MSLabel("hid", VarModel((sidorder))).setVisible(linkMap.get("HidLnk").get.isVisible))
      var sum = if (!porderswithArt.isEmpty) {
        if (!porderswithArt.get(orderEntity.orderNr, orderEntity.artNr, orderEntity.varNr, orderEntity.gebiNr).isEmpty) {
          porderswithArt.get(orderEntity.orderNr, orderEntity.artNr, orderEntity.varNr, orderEntity.gebiNr).get.map(_.amout).foldLeft(0f)(_ + _)
        } else orderEntity.amout
      } else orderEntity.amout
      var sum1 = if (!allStoresOrders.isEmpty) {
        if (!allStoresOrders.get(orderEntity.orderNr, orderEntity.artNr, orderEntity.varNr, orderEntity.gebiNr).isEmpty) {
          "/"+allStoresOrders.get(orderEntity.orderNr, orderEntity.artNr, orderEntity.varNr, orderEntity.gebiNr).get.map(_.amout).foldLeft(0f)(_ + _)
        } else ""
      } else ""
      //allStoresOrders
      //wmc.add(new MSLabel("orderAmount", VarModel((sum + sum1))).setVisible(linkMap.get("orderAmountLnk").get.isVisible))
	  wmc.add(new MSLabel("orderAmount", VarModel(if (orderEntity.poOrderTyp == "STOC")(sum +"/"+orderEntity.ordQty)else(sum + sum1))).setVisible(linkMap.get("orderAmountLnk").get.isVisible))
      var sidGiQty = if (!porderswithArt.isEmpty) {
        if (!porderswithArt.get(orderEntity.orderNr, orderEntity.artNr, orderEntity.varNr, orderEntity.gebiNr).isEmpty) {
          ""
        } else orderEntity.giQty
      } else orderEntity.giQty
      wmc.add(new MSLabel("gi", VarModel((sidGiQty))).setVisible(linkMap.get("giQtyLnk").get.isVisible))
      wmc.add(new MSLabel("orderTyp", VarModel((orderEntity.poOrderTyp))).setVisible(linkMap.get("ordTypeLnk").get.isVisible))
      item add wmc
    } //end of populateItem 
  } //end of art list DataView object
	/*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=ms.rootSession.getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  artListDataView.setItemsPerPage(pageSize)
  mainwmc.add(artListDataView)

  mainwmc.add(new TableClickSelectionBehavior("#parentHeaderTable"))
  mainwmc.add(new TableHighlightBehavior("#parentHeaderTable"))

  /** Adding the article list pager */
  var artListPager = new MSPagingNavigatorWithSizeControl("pager", artListDataView, linkMap.values.toList, false,
    (c: AjaxLink[String] with java.io.Serializable) => c.getId(),
    (c: AjaxLink[String]) => c.isVisible,
    (c: AjaxLink[String], s: Boolean) =>
      {
        /* When the user changes his preferences in the column selector then capture his preferences and store in map.  
     To re render the screen with same columns when user launches the screen next time.  */
        ms.rootSession.captureAndSetUserPreferenceinMap(c, s, this)
        c.setVisible(s)
      },this.getClass.getSimpleName) {
    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      ms.removeMsg(target)
      super.onAjaxEvent(target)
      mainwmc.add(artListDataView)
      target add mainwmc
      // First record in the current page is treated as selected parent this is necessary to jump to first Row after changing to a new page
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } //end of onAjaxEvent 
  } //end of artListPager
  mainwmc.add(artListPager)

  def generateDcRows(ord: OrderInfoEntity, item: Item[OrderInfoEntity], dcRV: RepeatingView, parentRowWmc: RowWMC[_]) = {
    val dcList = new RowWMC(dcRV.newChildId(), item)

    dcList.setOutputMarkupId(true)
    dcList.setOutputMarkupPlaceholderTag(true)
    //to generate alternate even odd rows whether it is article row or supplier row
    dcList.add(new AttributeModifier("class", getCssClass(ord.orderNr.toString() + ord.artNr.toString() + ord.varNr.toString() + ord.gebiNr.toString(), showAllOrders.toString())))
    dcRV.add(dcList)
    val dcWmc = MSWebMarkupContainer("dcWmc")
    dcWmc.setOutputMarkupId(true)
    dcWmc.setOutputMarkupPlaceholderTag(true)
    dcWmc.add(new MSLabel("subOrderNr", VarModel((ord.sOrder))))
    dcWmc.add(new MSLabel("subOrderDay", VarModel((RootApp.dateFormat format ord.orderDay))).setVisible(linkMap.get("orderDayLnk").get.isVisible))
    dcWmc.add(new MSLabel("subDelDay", VarModel(RootApp.dateFormat format ord.delDate)).setVisible(linkMap.get("delDayLnk").get.isVisible))
    dcWmc.add(new MSLabel("hierlfd", VarModel(ord.storeId)).setVisible(linkMap.get("HidLnk").get.isVisible))
    dcWmc.add(new MSLabel("substoreqty", VarModel(ord.amout)).setVisible(linkMap.get("orderAmountLnk").get.isVisible))
    dcWmc.add(new MSLabel("giqty", VarModel(ord.giQty)).setVisible(linkMap.get("giQtyLnk").get.isVisible))
    dcWmc.add(new MSLabel("storderTyp", VarModel(ord.soOrderTyp)).setVisible(linkMap.get("ordTypeLnk").get.isVisible))
    dcList.add(dcWmc)
  }
  var cssClass = false
  var artSelRow = 1

  def getCssClass(order: String, showAllOrders: String): String = {
    var index: Int = -1
    if (index == 0) cssClass_=(false)
    val reqCssClass = (cssClass match {
      case true  => "even " + order + " " + showAllOrders
      //"even"
      case false => "odd " + order + " " + showAllOrders
    }).concat((index != -1 && index == artSelRow - 1) match {
      case true  => " selected"
      case false => ""
    })
    cssClass_=(!cssClass)
    reqCssClass
  }

}