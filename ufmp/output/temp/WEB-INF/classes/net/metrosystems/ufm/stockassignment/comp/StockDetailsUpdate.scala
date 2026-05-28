package net.metrosystems.ufm.stockassignment.comp

import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootApp
import org.joda.time.DateTime
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.calc.CalcRoutine
import net.metrosystems.ufm.stockassignment.entity.StockAssignSelectedEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.stockassignment.entity.StockAssignArticleEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignStockDetailsEntity
import net.metrosystems.ufm.stockassignment.entity.StockOrderEntity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.stockassignment.entity.{StockAssignDCEntity, SplitEntity}

/*
 *UFM-285 allow recalc for all active items in one step
 *Update stock details for all items
 *  */
object StockDetailsUpdate {

  var calcRoutine = new CalcRoutine()

  /**To update the stock orders list which are recently created*/
  def updateStockDetails(ordersList: ListBuffer[StockAssignStockDetailsEntity], artList: ListBuffer[StockAssignArticleEntity], filterEntity: StockAssignSelectedEntity) = {
    /* Footer of the table, to show calculated values */
    /* ufmPrice is initialized to empty as it is not required to show average price */
    val bbxdLeadTime: Int = RootApp.bbxdLeadTime.toInt
    val deliveryDateToStore = DateUtil.toSqlDate(filterEntity.deliveryDaySID)

    artList.foreach(artEntity => {
      artEntity.dcEntities.foreach(dcEntity => {
        val stockOrdersList = ordersList.filter(order => {
          val deliveryDay = new DateTime(if (order.deliveryDay == null) null else order.deliveryDay)
          (order.artNr == artEntity.artNo && order.varNr == artEntity.varNo && order.gebiNr == artEntity.bundleNo && order.dcNr == dcEntity.dcno &&
            (deliveryDay.minusDays(bbxdLeadTime).isBefore(new DateTime(deliveryDateToStore)) || deliveryDay.minusDays(bbxdLeadTime).withTimeAtStartOfDay().equals(new DateTime(deliveryDateToStore).withTimeAtStartOfDay())))
        })

        var openStock = 0f; var assigned = 0f;
        try {
          var selectedOrderList = new ListBuffer[StockOrderEntity]()
          stockOrdersList.filter(_.isSelected).foreach(stockAssignmentstockDetailsEntity => {
            var selectedOrderEntity = new StockOrderEntity(ArtVarGeb(stockAssignmentstockDetailsEntity.artNr, stockAssignmentstockDetailsEntity.varNr, stockAssignmentstockDetailsEntity.gebiNr),
              stockAssignmentstockDetailsEntity.dcNr, /*QC19351 sasdEnty.vlHLfd */ 0, stockAssignmentstockDetailsEntity.vorbestArtId, stockAssignmentstockDetailsEntity.tid, stockAssignmentstockDetailsEntity.orderNo, stockAssignmentstockDetailsEntity.deliveryDay,
              stockAssignmentstockDetailsEntity.suppNo, stockAssignmentstockDetailsEntity.orderQuantity, (if (stockAssignmentstockDetailsEntity.physicalStock == None) Float.NaN else stockAssignmentstockDetailsEntity.physicalStock.get),
              stockAssignmentstockDetailsEntity.assignedStock, /*QC19351 sasdEnty.nnbp */ 0f, stockAssignmentstockDetailsEntity.ordArtId, true)
            selectedOrderEntity.setChangeType(StateChangeType.ADD)
            selectedOrderList.append(selectedOrderEntity)
          })
      selectedOrderList= selectedOrderList.filter(x => (dcEntity.orderList.groupBy(_.ordNo).contains(x.ordNo) || (!dcEntity.orderList.groupBy(_.ordNo).contains(x.ordNo) && x.remStock() > 0)))
          //var parent = stockAssignmentScreen.stockAssignDCPanel
          /** To set the calcRequired status in selected DC entity */
          setCalculationRequiredStatus(selectedOrderList, dcEntity)

          /* Capture the state of a selected order in DC */
          dcEntity.orderList.foreach(existingOrderEntity => {
            if (!selectedOrderList.exists(orderEntity => orderEntity.ordNo == existingOrderEntity.ordNo)) {
              //   existing order is de-selected 
              if (existingOrderEntity.getChangeType == StateChangeType.ADD) {
                //   de-selected and it is having ADD status 
                dcEntity.orderList.-=(existingOrderEntity)
              } else {
                existingOrderEntity.isSelected_=(false)
                setOrderDistributionQuantity(existingOrderEntity, dcEntity)
                existingOrderEntity.setChangeType(StateChangeType.DELETE)
              }
            } else {
              existingOrderEntity.isSelected_=(true)
              if (existingOrderEntity.getChangeType == StateChangeType.DELETE)
                existingOrderEntity.setChangeType(StateChangeType.NONE)
            }
          })

          //     Remaining newly selected orders will be added with StateChangeType ADD 
          selectedOrderList.foreach(selectedOrder => {
            if (!dcEntity.orderList.exists(orderEntity => orderEntity.ordNo == selectedOrder.ordNo)) {
              //Get the new split entities, either from MD or for existing store of that DC 
              dcEntity.ordStMap.+=(selectedOrder.ordNo -> getSplitEntitiesForNewOrder(dcEntity, selectedOrder))
              selectedOrder.isSelected_=(true)
              dcEntity.orderList.append(selectedOrder)
            }
          })

          /* Set the + sign for remstock if required */
          dcEntity.canSelAddlStock_=(false)

          /* Recalculate the calculation fields of an article entity */
          artEntity.evaluateCalcFields()
          /* To set the state change type of a selected article */
          artEntity.setChangeType(StateChangeType.UPDATE)

          /* To check the status of change type, remove this later */
          dcEntity.orderList.foreach(ele => {
            var selectedStatus = "()"; if (ele.isSelected) selectedStatus = "(X)";
            log.debug(ele.ordNo + selectedStatus + ele.getChangeType + "  DistQty:" + ele.distQty)
          })
          dcEntity.ordStMap.foreach(mapEle => {
            log.debug(mapEle._1 + "  " + mapEle._2.foldLeft(0f)((splitsAssignedQuantity, splitEntity) => splitsAssignedQuantity + (splitEntity.dist1 + splitEntity.dist2 + splitEntity.dist3 + splitEntity.dist4)))
          })
          /* end of check prints */

          /* Get the total assigned qty only when the stock is distributed to this article only from all selected orders */
          var assignedQuantityToArticle = getAssignedQuantity(dcEntity, selectedOrderList)

          /* If orders are changed, QC_14170 related fix */
          if (dcEntity.isCalcRequired) {
            var remainingQuantity = dcEntity.remQty
            var totalAssignedQuantity = dcEntity.stEntities.foldLeft(0f)((assignedQuantity, storeEntity) => (assignedQuantity + storeEntity.assQty))
            log.info("Total Assigned Quantity:" + totalAssignedQuantity + " Assigned QuantityToArticle:" + assignedQuantityToArticle + " RemainingQuantity" + remainingQuantity)
            log.info("TotalAssignedQuantity - (assigned + remaminingQty):" + (totalAssignedQuantity - (assignedQuantityToArticle + remainingQuantity)))
            if ((assignedQuantityToArticle + remainingQuantity) < totalAssignedQuantity) {
              log.info("Remaining Stock is not enough to distribute the store assigned quantities, show store view" + (totalAssignedQuantity - (assignedQuantityToArticle + remainingQuantity)))
              //parent.getMainPage.showInfoMsg(parent.getMainPage.getKeyVal("remStockNotEnough") + (totalAssignedQuantity - (assignedQuantityToArticle + remainingQuantity)), target)
              /* Orders are chenged so we need to set the status of all stores to update, before call the calculation */
              artEntity.setStoreUpdateStatus()
            } else {
              if ((dcEntity.wishQty > dcEntity.assQty) && (dcEntity.wishQty <= (assignedQuantityToArticle + remainingQuantity))) {
                /* Automatic distribution has to be done and do calculate for DC, the total available qty is sufficient for store wish */
                log.info("Automatic DC distibution[Total available quantity is sufficient for store wish], Wish:" + dcEntity.wishQty + " Assigned:" + dcEntity.assQty)
                dcEntity.assQty_=(dcEntity.wishQty)
                performCalc4AllItems(artEntity, artEntity.DC, dcEntity.dcno)

              } else if ((dcEntity.wishQty > dcEntity.assQty) && (dcEntity.wishQty > (assignedQuantityToArticle + remainingQuantity))) {
                /* Automatic distribution has to be done and do calculate for DC */
                log.info("Automatic  DC distibution [Total available qty is not sufficient for store wish], Wish:" + dcEntity.wishQty + " Assigned:" + dcEntity.assQty)
                dcEntity.assQty_=(dcEntity.assQty + remainingQuantity)
                performCalc4AllItems(artEntity, artEntity.DC, dcEntity.dcno)
              } else {
                log.info("Rem Stock is enough to distribute the store assigned quantities, show article view")
                /* Orders are chenged so we need to set the status of all stores to update, before call the calculation */
                artEntity.setStoreUpdateStatus()
                /* Run calc routine at store level, if the assigned quantity is sufficient */
                artEntity.doRunCalcRoutine(artEntity.STORE, calcRoutine)

              }

              /* As calc is already done, set the calc status of that DC is false */
              dcEntity.isCalcRequired_=(false)
            } //end of available stock check.
          } //end of orders changed status
          artEntity.evaluateCalcFields()
          log.debug("The order selection modified status:" + dcEntity.isCalcRequired)
          /* close the model window */

        } catch {

          case e: Throwable => {
            log.error("updateStockDetails failed ", e)
          }
        }
      })
    })

  }

  /**
   * To get the split entities list buffer for a selected article.
   */
  def getSplitEntitiesForNewOrder(dcEntity: StockAssignDCEntity, orderEntity: StockOrderEntity): ListBuffer[SplitEntity] = {
    /* To get the list of split entities, of stores which are available in that DC 
     * with zero assigned quantities */
    var splitEntityList = new ListBuffer[SplitEntity]()

    /* The tid of order entity will become tid_lief of split entity, that is distribution record 2nd table.*/
    if (doesOrderExistsInMap(dcEntity, orderEntity)) {
      dcEntity.stEntities.foreach(storeEnty => {
        var existSplitEntityOption = getExistingSplit(storeEnty.hier_lfd, dcEntity, orderEntity)
        if (existSplitEntityOption != None) {
          var existSpEnty = existSplitEntityOption.get
          /* To get the existing tid of a record, we fetched from ordStMap */
          splitEntityList.append(SplitEntity(storeEnty.hier_lfd, 0f, 0f, 0f, 0f, existSpEnty.tid, orderEntity.tid))
        } else {
          splitEntityList.append(SplitEntity(storeEnty.hier_lfd, 0f, 0f, 0f, 0f, -1, orderEntity.tid))
        }
      })
    } else {
      dcEntity.stEntities.foreach(storeEntity => { splitEntityList.append(SplitEntity(storeEntity.hier_lfd, 0f, 0f, 0f, 0f, -1, orderEntity.tid)) })
    } //end of existing order in ordStMap check.

    splitEntityList

  }

  def getExistingSplit(storeHierLfd: Int, dcEntity: StockAssignDCEntity, orderEntity: StockOrderEntity): Option[SplitEntity] = {
    var existSplitEntity: Option[SplitEntity] = None
    existSplitEntity = dcEntity.ordStMap.get(orderEntity.ordNo).get.find(_.storeId == storeHierLfd)
    existSplitEntity
  }

  /**
   * To know whether the given order exists in ordStMap,
   * Note:- If the order is not exists in orderList it might exists in ordStMap,
   * to maintain the tid of existing records this is necessary.
   */
  def doesOrderExistsInMap(dcEntity: StockAssignDCEntity, orderEntity: StockOrderEntity): Boolean = dcEntity.ordStMap.get(orderEntity.ordNo) != None

  /**
   * If any order is de-selected, already distributed quantity to the stores has to be removed
   * from the existing value of an order
   */
  def setOrderDistributionQuantity(existingOrderEntity: StockOrderEntity, dcEntity: StockAssignDCEntity): Unit = {
    var lbSpEnty = dcEntity.ordStMap.getOrElse(existingOrderEntity.ordNo, new ListBuffer())
    val totalAssQty = lbSpEnty.foldLeft(0f)((splitsAssQty, spEnt) => splitsAssQty + (spEnt.dist1 + spEnt.dist2 + spEnt.dist3 + spEnt.dist4))
    existingOrderEntity.distQty_=(existingOrderEntity.distQty - totalAssQty)
  }

  /**
   * To know whether the orders are changed by the user or not.
   */
  def setCalculationRequiredStatus(selectedStockOrders: ListBuffer[StockOrderEntity], dcEntity: StockAssignDCEntity): Unit = {
    var isCalculationRequired = false
    if (!dcEntity.isCalcRequired) {
      // Remaining newly selected orders will be added with StateChangeType ADD 
      selectedStockOrders.foreach(selOrder => {
        if (orderChanged(dcEntity.orderList, selOrder.ordNo)) {
          isCalculationRequired = true
        }
      })

      if (!isCalculationRequired && (selectedStockOrders.size < dcEntity.orderList.filter(_.isSelected).size)) {
        isCalculationRequired = true
      }

      if (!dcEntity.isCalcRequired && isCalculationRequired) {
        dcEntity.isCalcRequired_=(isCalculationRequired)
      }
    } //end of check box selection check.   
  }

  /**
   * To know whether the given order number is exists in a given list.
   * In any one of the following scenarios is true it will return true.
   * 1. Earlier the given order is not selected
   * 2. The given order is selected newly
   */
  def orderChanged(stockOrdersList: ListBuffer[StockOrderEntity], selOrdNo: Int): Boolean = {
    ((stockOrdersList.filter(order => (order.ordNo == selOrdNo && order.isSelected == false)).size > 0)) 
        //||(stockOrdersList.filter(order => (order.ordNo == selOrdNo)).size == 0))
  }

  /**
   * To get the assigned quantity for an article of a selected orders.
   */
  def getAssignedQuantity(selectedDCEntity: StockAssignDCEntity, selectedOrders: ListBuffer[StockOrderEntity]): Float = {
    var assignedQuantity = 0f
    selectedOrders.foreach(selectedOrder => {
      assignedQuantity = assignedQuantity + selectedDCEntity.ordStMap.getOrElse(selectedOrder.ordNo, new ListBuffer[SplitEntity]()).foldLeft(0f)(_ + _.dist1)
    })
    assignedQuantity
  } //end of getAssignedQty

  /**To perform calculation routine for the seletced article */
  def performCalc4AllItems(selectedArticle: StockAssignArticleEntity, level: String, dcNo: Int = -1): Unit = {
    /* Call the calculation routine here and to the respective operations.*/
    log.debug("Calc routine begin")
    /* Article assigned value is changed, call the calc routine, on article level */
    selectedArticle.doRunCalcRoutine(level, calcRoutine, dcNo)
    log.debug("Calc routine ends")
    /* To set the calculation fields, based on the newly modified wish and assigned stock */
    selectedArticle.evaluateCalcFields
  }

}