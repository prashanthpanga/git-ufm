package net.metrosystems.ufm.totalOrderAmount

import java.lang.Override
import scala.annotation.serializable
import scala.collection.JavaConversions.{asScalaBuffer, bufferAsJavaList, seqAsJavaList}
import scala.collection.mutable.{HashMap, ListBuffer, ListMap}
import scala.math.BigDecimal.{int2bigDecimal, javaBigDecimal2bigDecimal}
import org.apache.wicket.AttributeModifier
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.image.Image
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import org.apache.wicket.model.Model
import org.apache.wicket.request.mapper.parameter.PageParameters
import org.apache.wicket.request.resource.ContextRelativeResource
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.component.MSPagingNavigatorWithSizeControl
import net.metrosystems.base.web.component.label.{MSCurrencyLabel, MSLabel}
import net.metrosystems.base.web.component.link.MSIndicatingAjaxLink
import net.metrosystems.base.web.model.VarModel
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.totalOrderAmount.entity.TOAEntity
import net.metrosystems.ufm.totalOrderAmount.glue.{ToaEntry, TotalOrderAmountMainGlue}
import org.apache.wicket.ajax.markup.html.AjaxLink
import net.metrosystems.base.web.component.wmc.RowWMC

class TotalOrderAmountPanel(id: String, pageParam: PageParameters) extends Panel(id) {
  log.debug("Sessions Locale : " + getSession().getLocale())
  //  val rootSession = getSession().asInstanceOf[RootSession]

  /*
   * There are at least 3 Lists working together
   *  1) rawDataFromDB - as the name indicates that holds the data as it comes from DB
   *  		that list will be grouped by DC and lead to the
   *  2) displayList holds temporary the data during grouping (list will later be reused) 
   *  3) groupedBaseList - here are the values group by DC , that list is initially copied from displayList
   *  	 that list will be sorted and then be copied to the
   *  4) displayList that is used for display in ListDataProvider.
   *  
   *  in case of resorting the displaylist will be cleared,  the groupedBaseList will be sorted and appended to the displaylist again. 
   *  
   *  Have in mind that the displayList is used in a ListDataProvider - and cannot be replaced there
   *  Therefore you have to clear() THAT list and add the new stuff in right order  - use the ++= operator
   */

  val rawDataFromDB: java.util.List[ToaEntry] = new java.util.ArrayList()
  val displayList: ListBuffer[TOAEntity] = new ListBuffer()
  var pageSize = 20
  // val groupedBaseList = displayList.toList // !!!is to be definded after point 2 ...!!!

  /*
   * remove Menu, because this Dialog shall not have a menu
   */
  //this.menulv.setVisible(false)

  /* ****************************************
   * *****            SORTING
   * **************************************** 
   */
  def createIndicatingAjaxLink(id: String, whNo: String, linkMap: ListMap[String, AjaxLink[String] with java.io.Serializable]) = {
    var ascendingSort = true
    val result = new MSIndicatingAjaxLink[String](id) with java.io.Serializable {
      def onClick(target: AjaxRequestTarget) {
        displayList.clear()

        val min = BigDecimal(0)
        val isGTNull = (bd: BigDecimal) => { bd > min }

        var sortingAlg =
          this.getId() match {
            case "suppNoLnk" if ascendingSort => (a1: TOAEntity, a2: TOAEntity) => { if (a1.supplNo < a2.supplNo) true else false }
            case "suppNoLnk" => (a1: TOAEntity, a2: TOAEntity) => { if (a1.supplNo > a2.supplNo) true else false }
            case "suppNameLnk" if ascendingSort => (a1: TOAEntity, a2: TOAEntity) => { if (a1.name.compareToIgnoreCase(a2.name) < 0) true else false }
            case "suppNameLnk" => (a1: TOAEntity, a2: TOAEntity) => { if (a1.name.compareToIgnoreCase(a2.name) > 0) true else false }
            case ("whNoLnk" | "whNoLnk2") if ascendingSort => (a1: TOAEntity, a2: TOAEntity) => {
              if (isGTNull(a1.values(whNo)) && isGTNull(a2.values(whNo))) {
                a1.values(whNo) < a2.values(whNo)
              } else {
                if (isGTNull(a1.values(whNo))) true else false
              }
            }
            case ("whNoLnk" | "whNoLnk2") => (a1: TOAEntity, a2: TOAEntity) => {
              if (isGTNull(a1.values(whNo)) && isGTNull(a2.values(whNo))) {
                a1.values(whNo) > a2.values(whNo)
              } else {
                if (isGTNull(a1.values(whNo))) true else false
              }
            }
            case "whNoLnk_kg" if ascendingSort => (a1: TOAEntity, a2: TOAEntity) => {
              if (isGTNull(a1.values(whNo + "_kg")) && isGTNull(a2.values(whNo + "_kg"))) {
                a1.values(whNo + "_kg") < a2.values(whNo + "_kg")
              } else {
                if (isGTNull(a1.values(whNo + "_kg"))) true else false
              }
            }
            case "whNoLnk_kg" => (a1: TOAEntity, a2: TOAEntity) => {
              if (isGTNull(a1.values(whNo + "_kg")) && isGTNull(a2.values(whNo + "_kg"))) {
                a1.values(whNo + "_kg") > a2.values(whNo + "_kg")
              } else {
                if (isGTNull(a1.values(whNo + "_kg"))) true else false
              }
            }
            case "whNoLnk_stk" if ascendingSort => (a1: TOAEntity, a2: TOAEntity) => {
              if (isGTNull(a1.values(whNo + "_stk")) && isGTNull(a2.values(whNo + "_stk"))) {
                a1.values(whNo + "_stk") < a2.values(whNo + "_stk")
              } else {
                if (isGTNull(a1.values(whNo + "_stk"))) true else false
              }
            }
            case "whNoLnk_stk" => (a1: TOAEntity, a2: TOAEntity) => {
              if (isGTNull(a1.values(whNo + "_stk")) && isGTNull(a2.values(whNo + "_stk"))) {
                a1.values(whNo + "_stk") > a2.values(whNo + "_stk")
              } else {
                if (isGTNull(a1.values(whNo + "_stk"))) true else false
              }
            }
          }

        // sorting by name or no will sort all elements, otherwise the sorting is only for corresponding Warehouse
        val (hasDataForSorting, hasNotDataForSorting) = {
          log.debug("getId() gives: " + this.getId())
          if (this.getId() == "suppNoLnk" || this.getId() == "suppNameLnk") {
            log.debug("found SuppNoLnk or suppNameLnk")
            (groupedBaseList, Nil)

          } else {
            log.debug("go for partition")
            groupedBaseList.partition(_.values.contains(whNo))
          }
        }

        log.debug("hasDataForSorting size: " + hasDataForSorting.size)
        log.debug("hasNotDataForSorting size: " + hasNotDataForSorting.size)

        displayList ++= hasDataForSorting.sortWith(sortingAlg)
        displayList ++= hasNotDataForSorting

        ascendingSort = !ascendingSort
        toaWmc.addOrReplace(toaDv)
        target.add(toaWmc)
      }
    }
    result.setOutputMarkupId(true)
    linkMap += (id -> result)
    result
  }

  val eksg = pageParam.getValues("eksg").head.toString

  val orderday = {
    val dat = pageParam.get("orderday").toString match {
      case s: String if s.size > 0 => ; getSession().asInstanceOf[RootSession].dateFormat.parse(s)
      case _ => log.debug("oderday not given"); null
    }
    log.debug("orderdate is: " + dat)
    dat
  }

  val deliveryfrom = {
    getSession().asInstanceOf[RootSession].dateFormat.parse(pageParam.get("deliveryfrom").toString)
  }
  val deliveryuntil = {
    getSession().asInstanceOf[RootSession].dateFormat.parse(pageParam.get("deliveryuntil").toString)
  }
  log.debug("after sdf.format dateFormat parse ...- deliveryfrom:  " + deliveryfrom + ", ...until: " + deliveryuntil)

  /* ****************************************
   * *****    DATA LOADING FROM DB
   * **************************************** 
   */
  if (pageParam.getValues("supplier").head.toString == "") {
    if (pageParam.getValues("deliveryfrom").head.toString == pageParam.getValues("deliveryuntil").head.toString) {
      var entryList = new TotalOrderAmountMainGlue().loadAllOneDay(
        eksg,
        if (orderday == null) null else new java.sql.Date(orderday.getTime()),
        new java.sql.Date(deliveryfrom.getTime()))
        //rawDataFromDB ++ entryList
       // QC 22813 
       rawDataFromDB.addAll(entryList)
       
    } else {
      var entryList = new TotalOrderAmountMainGlue().loadAllT(
        eksg,
        orderday,
        deliveryfrom,
        deliveryuntil)
       // rawDataFromDB ++ entryList
       // QC 22813 
       rawDataFromDB.addAll(entryList)
    }
  } else {
    val supplier = pageParam.getValues("supplier").head.toString
    val supplierList = supplier.split(",").toList
    val inputList = supplierList map (_ => "?") mkString (",")
    //differentiate for either one day or a time range
    if (pageParam.getValues("deliveryfrom").head.toString == pageParam.getValues("deliveryuntil").head.toString) {
      var entryList = new TotalOrderAmountMainGlue().loadPartOneDay(
        eksg,
        supplierList,
        orderday,
        deliveryfrom, inputList)
     // rawDataFromDB ++ entryList
         // QC 22813 
        rawDataFromDB.addAll(entryList)
    } else {
      var entryList = new TotalOrderAmountMainGlue().loadPart(
        eksg,
        supplierList,
        orderday,
        deliveryfrom,
        deliveryuntil,
        inputList)
    
        
      // rawDataFromDB ++ entryList
         // QC 22813 
        rawDataFromDB.addAll(entryList)
    }
  }

  /*
   *  Data - DO REMOVE in Prod
   */
  /*
  implicit def intToBigDec(i: Int) = new java.math.BigDecimal(i)
  rawDataFromDB ++ List(
    new ToaEntry(54132, 24400, 56245, "pommes", 20, 20),
    new ToaEntry(54132, 42200, 25730, "pommes", 20, 20),
    new ToaEntry(54133, 24400, 56245, "pommes", 20, 20),
    new ToaEntry(54133, 42200, 78350, "pommes", 20, 20),
    new ToaEntry(54136, 24400, 1532, "pommes", 20, 20))
	*/
  // Create a list of all WareHouseNo  
  var whBuf = new ListBuffer[ToaEntry]
  if (!rawDataFromDB.isEmpty) {
    whBuf += rawDataFromDB.head
    for (i <- rawDataFromDB) {
      var k: Int = 1
      for (j <- whBuf) {
        if (i.whNo == j.whNo)
          k = 0
      }
      if (k == 1)
        whBuf += i
    }

    /*  Idea is to group the List of all Data first by SupplierNo
     * that will result in a map with SupplierNo and a List of all Data for that SuppNo.
     * 
     * Each of that Lists for one supplier will be grouped by WHNO (WareHouseNo)
     * than for  per Supplier per DC a sum will be calculated for kgt, stk and amount.
     * and will be stored in a Map under key to whoNo, whoNo_kg and whoNo_stk 
     * 
     * By having a map with all keys per Who, the sorting can be done easier
     */
    val groupBySupLists = rawDataFromDB.groupBy(_.supplNo)
    val eL = for ((supNo, singleSupList) <- groupBySupLists) yield {
      val supName = singleSupList.head.name
      //val groupByWHNOList = singleSupList.groupBy(_.whNo).toList.sortBy(_._1)
      val groupByWHNOList = singleSupList.groupBy(_.whNo)
      var result = HashMap[String, BigDecimal]()
      for ((dcNo, singleWHNoList) <- groupByWHNOList) {
        val sortedSingleWHNoList = singleWHNoList.sortWith((a: ToaEntry, b: ToaEntry) => a.toaSum.compareTo(b.toaSum) > 0)
        val kg = sortedSingleWHNoList.map(_.kg).foldLeft(new java.math.BigDecimal(0))((a, b) => a.add(b))
        result.put(dcNo + "_kg", kg)
        val stk = sortedSingleWHNoList.map(_.stk).reduce(_ + _)
        result.put(dcNo + "_stk", stk)
        val amount = sortedSingleWHNoList.map(_.toaSum).foldLeft(new java.math.BigDecimal(0))((a, b) => a.add(b))
        result.put(dcNo.toString, amount)
      }
      new TOAEntity(supNo, supName, result)
    }
    displayList ++= eL.toList
  }

  val groupedBaseList = displayList.toList

  val whList = whBuf.toList

  displayList.clear()
  //sorting on the amount of the first WH
  var noOfElementsInFirstWarehouse = groupedBaseList.count(_.values.contains(whList.head.whNo.toString))
  displayList ++= (if (noOfElementsInFirstWarehouse > 1) {
    // List with more than two records are sorted ...
    groupedBaseList.sortWith((a1, a2) => {
      // ATTENTION  TAKE CARE that not all TOAEntitys must have the first whNo - So the following  will cause trouble
      // if there are more than one WH on loading ... .
      //      a1.values(whList.head.whNo.toString) < a2.values(whList.head.whNo.toString)
      if (a1.values.contains(whList.head.whNo.toString) && a2.values.contains(whList.head.whNo.toString) ) {
        a1.values(whList.head.whNo.toString) < a2.values(whList.head.whNo.toString)
      } else {
        if (a1.values.contains(whList.head.whNo.toString)) true else false
      }
    })
  } else {
    // No sorting if List has only one record     
    groupedBaseList
  })
  // Sorting data initally by first WHNO
  //  val (hasDataForSorting, hasNotDataForSorting) = groupedBaseList.partition(_.values.contains(whList.head.whNo))
  //  displayList ++= hasDataForSorting.sortWith((a1, a2) => {
  //    if (a1.values(whList.head.whNo.toString) != null && a2.values(whList.head.whNo.toString) != null) {
  //      a1.values(whList.head.whNo.toString) < a2.values(whList.head.whNo.toString)
  //    } else {
  //      if (a1.values(whList.head.whNo.toString) != null) true else false
  //    }
  //  })
  //  displayList ++= hasNotDataForSorting

  //    val sortedList = groupedBaseList.sortWith((a1, a2) => {  a1.name.compareToIgnoreCase(a2.name) > 0 })
  //    displayList ++= groupedBaseList.sortWith((a1, a2) => {  a1.name.compareToIgnoreCase(a2.name) > 0 })

  /* ****************************************
   * *****   GUI
   * **************************************** 
   */
  var toaLdv = new ListDataProvider(displayList)
  var lagerLdv = new ListDataProvider(whList)

  var toaWmc = new WebMarkupContainer("toaWmc")
  var linkMap = ListMap[String, AjaxLink[String] with java.io.Serializable]();
  add(toaWmc)
  toaWmc.add(createIndicatingAjaxLink("suppNoLnk", "0", linkMap))
  toaWmc.add(createIndicatingAjaxLink("suppNameLnk", "0", linkMap))

  var lagerDv = new DataView[ToaEntry]("lagerDv", lagerLdv) {
    @Override
    def populateItem(item3: Item[ToaEntry]) {
      var lagerEntry: ToaEntry = item3.getModelObject
      item3.setOutputMarkupId(true)
      var lagerlnk = createIndicatingAjaxLink("whNoLnk", lagerEntry.whNo.toString, linkMap)
      item3.add(lagerlnk)
      item3.add(createIndicatingAjaxLink("whNoLnk2", lagerEntry.whNo.toString, linkMap))
      item3.add(createIndicatingAjaxLink("whNoLnk_kg", lagerEntry.whNo.toString, linkMap))
      item3.add(createIndicatingAjaxLink("whNoLnk_stk", lagerEntry.whNo.toString, linkMap))
      lagerlnk.add(new MSLabel("lagerNo", VarModel(lagerEntry.whNo.toString)))
    }
  }
  lagerDv.setOutputMarkupId(true)
  toaWmc.add(lagerDv)

  /*  iterates over all Suppliers TOAEntity s 
   *  REMINDER - TOAEntity is not ToaEntry !!! 
   */
  var toaDv = new DataView[TOAEntity]("toaLv", toaLdv) {
    @Override
    def populateItem(item2: Item[TOAEntity]) {
      var toaEntity: TOAEntity = item2.getModelObject()
      item2.setOutputMarkupId(true)
      val toaWmc2 = new RowWMC("toaWmc2",item2)
      toaWmc2.setOutputMarkupId(true)
      item2 add toaWmc2

      var itemsPerPage = getItemsPerPage
      if (pageSize != itemsPerPage) {
        pageSize = itemsPerPage.toInt
      }

     toaWmc2.add(new AttributeModifier("class", true,
        new Model[String](if (item2.getIndex() % 2 == 0) "even" else "odd")))
      toaWmc2.add(new MSLabel("toaSupllierNo", VarModel(toaEntity.supplNo)))
      toaWmc2.add(new MSLabel("toaSupplierName", VarModel(toaEntity.name)))

      // display Data for each DC for current Supplier
      var toaAmountLv = new DataView[ToaEntry]("toaAmountLv", lagerLdv) {
        @Override
        def populateItem(item: Item[ToaEntry]) {
          var toaEntry2: ToaEntry = item.getModelObject()
          item.setOutputMarkupId(true)

          // one Supplier might have Goods for different Warehouses ...
          if (toaEntity.values.contains(toaEntry2.whNo.toString)) {
            item.add(new MSCurrencyLabel("toaAmount", VarModel(toaEntity.values(toaEntry2.whNo.toString))))
            if (toaEntity.values.contains(toaEntry2.whNo.toString + "_kg")) {
              item.add(new MSLabel("toaKgValue", VarModel(toaEntity.values(toaEntry2.whNo.toString + "_kg").toString)))
            } else {
              item.add(new MSLabel("toaKgValue", VarModel("")))
            }
            if (toaEntity.values.contains(toaEntry2.whNo.toString + "_stk")) {
              item.add(new MSLabel("toaStkValue", VarModel(toaEntity.values(toaEntry2.whNo.toString + "_stk").toString)))
            } else {
              item.add(new MSLabel("toaStkValue", VarModel("")))
            }
          } else {
            item.add(new MSLabel("toaAmount", VarModel("")))
            item.add(new MSLabel("toaKgValue", VarModel("")))
            item.add(new MSLabel("toaStkValue", VarModel("")))
          }
        }
      }
      toaWmc2.add(toaAmountLv)
      item2 add toaWmc2
    }
  }
    /*UFM-524 Usability - Ease up screen handling by saving number of lines user-screen individual*/
  val userPreferedRows=getSession().asInstanceOf[RootSession].getUserPreferedRowsInDB(this.getClass.getSimpleName)
  if(userPreferedRows!=0)pageSize=userPreferedRows
  toaDv.setItemsPerPage(pageSize)
  toaDv.setOutputMarkupId(true)

  toaWmc.setOutputMarkupId(true)
 // toaWmc2.setOutputMarkupId(true)
  toaWmc.add(toaDv)
 // toaWmc2.add(toaDv)

  toaWmc.add(new MSPagingNavigatorWithSizeControl("pager2", toaDv, null, false,
    null,
    null, null,this.getClass.getSimpleName){    

    override protected def onAjaxEvent(target: AjaxRequestTarget): Unit = {
      super.onAjaxEvent(target)
      toaWmc.add(toaDv)
      target add toaWmc
      target.appendJavaScript("$('input[tabindex=1]').select();")
    } 
  })
  if (displayList.isEmpty) {
    toaWmc.setVisible(false)
  }
  val img = new Image("empty", new ContextRelativeResource("/img/emptySet.png"))
  img.setVisible(displayList.isEmpty())
  log.debug("visibility of emptySet.png: " + displayList.isEmpty())
  add(img)
}