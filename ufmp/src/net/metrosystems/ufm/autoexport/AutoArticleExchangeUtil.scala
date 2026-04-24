package net.metrosystems.ufm.autoexport

import scala.collection.mutable.HashMap
import scala.collection.mutable.ListBuffer
import scala.collection.immutable.ListMap
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.ufm.common.calc.CalcRoutine
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.ufm.stockassignment.entity.StockAssignExchangeArtEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignDCEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignArticleEntity
import net.metrosystems.ufm.stockassignment.entity.StockAssignStoreEntity
import net.metrosystems.base.web.RootApp
import scala.math._


object AutoArticleExchangeUtil {

  def exchangeArtDCValidate(lbExArt: ListBuffer[StockAssignExchangeArtEntity], selDCLb: ListBuffer[StockAssignDCEntity]): Unit = {

    val lbExDCNrs = new ListBuffer[Int]()
    // var selDCLb: ListBuffer[StockAssignDCEntity] = new ListBuffer()

    // val selEnt = mainPage.stockAssignArtList.selectedArticle
    // selDCLb = selEnt.dcEntities

    val lbArtGroup = lbExArt.groupBy(a => a.art_no).values
    lbArtGroup.foreach(artEle => { /// grouped article list
      /* preparing exchangeable artcile's DC list*/
      artEle.foreach(ele => lbExDCNrs.append(ele.dcEntity.dcNr))

      /* check for the selected dc's are existing in the exchagneable article dc list .
	        * If not exists all the dc's in the exchageable article dc list then remove  the article from the exchageable list. 
	        *  */
      var blnRemove = false
      selDCLb.foreach(dcEle => { if (!lbExDCNrs.contains(dcEle.dcno)) blnRemove = true }) // end of selected DC List Loop

      /*remove no matching article from exchangeable article list */
      // if (blnRemove) artEle.foreach(ele => lbExArt.-=(ele))

      /*clear for each grouped collection*/
      lbExDCNrs.clear()
    }) // end of grouped article list
  }

  /* Check for selected article DC's store  matching with exchangeable article DC's store  
	 * if selected article dc's store  list not match with exchangeable article dc's store  list then remove exchangeable article from the list
	 * */
  def exchangeArtDCStoreValidate(lbExArt: ListBuffer[StockAssignExchangeArtEntity], selDCLb: ListBuffer[StockAssignDCEntity]): Unit = {

    val lbExDCNrs = new ListBuffer[Int]
    val hmExDCStores = new HashMap[Int, ListBuffer[Int]]
    val lbArtStoreGroup = lbExArt.groupBy(a => a.art_no).values

    lbArtStoreGroup.foreach(artEle => { /// grouped article list

      /* preparing exchangeable artcile's DC list*/
      artEle.foreach(ele => {
        lbExDCNrs.append(ele.dcEntity.dcNr)
        val lbExStores = new ListBuffer[Int]
        /*collecting the all the store for each DC*/
        ele.dcEntity.stEntities.foreach(stEle => lbExStores.append(stEle.hierLFD))

        /*Preparing HM using key:dcNr and value:List of stores */
        hmExDCStores += (ele.dcEntity.dcNr -> lbExStores)
      }) // end of  artEle.foreach

      /* check for the selected dc's store are existing in the exchagneable article dc's  store list .
	        * If not exists all the dc's stores in the exchageable article dc's store list then remove  the article from the exchageable list. 
	        *  */
      var blnRemove = false
      selDCLb.foreach(dcEle => { // selected DC List Loop
        if (lbExDCNrs.contains(dcEle.dcno)) {
          /*get all the store for the matching DC */
          val lbSt = hmExDCStores.get(dcEle.dcno).getOrElse(new ListBuffer())

          /* check for the wish stores only*/
          val selStore = dcEle.stEntities.filter(_.wishQty > 0)

          selStore.foreach(stEle => {
            if (!lbSt.contains(stEle.hier_lfd)) blnRemove = true
          }) // end of selStore.foreach

        } // end of contains 
      }) // end of selected DC List Loop

      /*remove no matching article from exchangeable article list */
      // if (blnRemove) artEle.foreach(ele => lbExArt.-=(ele))

      /*clear for each grouped collection*/
      lbExDCNrs.clear()
      hmExDCStores.clear()
    }) // end of grouped article list     

  } // end of exchangeArtDCStoreValidate

  def addExcahngeArticles(exArtLb: ListBuffer[StockAssignArticleEntity], masterList: ListBuffer[StockAssignArticleEntity],
                          selectedArticle: StockAssignArticleEntity = null, puar: Int = -1,isFromBBD:Boolean =false,isFromAutoExport:Boolean = false): (Boolean,  ListBuffer[StockAssignArticleEntity]) = {
    log.info(s"${RootAppConstants.TRANS_BEGIN} addExcahngeArticles for autoexchange process started. exArtLb:"+exArtLb.map { _.avg }.mkString(","))
    var isAdded = false
    var existingStLb: ListBuffer[StockAssignStoreEntity] = new ListBuffer()
    var selDCLb: ListBuffer[StockAssignDCEntity] = new ListBuffer()
    var storesMisMatched = false
    val _masterList = masterList
    var calcRoutine = new CalcRoutine()
    try {
      var selectedArt = selectedArticle
      log.info("  stockAssignArtList.selectedArticle.artNo: " + selectedArt.avg)
      if (exArtLb != null && exArtLb.size > 0)
      selectedArt.dcEntities.foreach(dcEle =>
        dcEle.stEntities.foreach(stEle => {

          if (selectedArt.wishQty > 0) {
            /*round the percentage  to two decimal places */
            val qtyGap = if (dcEle.quantityGap < 0f) math.abs(dcEle.quantityGap) else dcEle.wishQty
            val tmpPerct = (((stEle.wishQty - stEle.assQty) * 100) / qtyGap).toFloat
            stEle.artDistPerct_=(tmpPerct)
            /*assign parent article wish qty to temp wish qty for push qty for the child articles  */
            stEle.exArtTempWishQty_=(dcEle.wishQty)
            log.info(" selected article => " + selectedArt.avg + " store wish Qty: " + stEle.wishQty + "store ass Qty:" + stEle.assQty + " store :" + stEle.sid + "  DCNr:" + dcEle._dcno + "DC moq: " + dcEle.moq + " stEle.artDistPerct: " + stEle.artDistPerct + " qtyGap :" + qtyGap)
          }
        }))

      /* Participated in article exchange as parent. */
      selectedArt.isArtExchange_=(true)
      calcRoutine.reqPerc = selectedArt.reqPerc
      
      selDCLb = selectedArt.dcEntities
      if (exArtLb != null && exArtLb.size > 0) {
        /* loop through each exchangeable article to set qty at store level*/
        exArtLb.foreach(exArtEle => {
          var artLevelAssigQty = 0f
          var dcLevelAssigQty = 0f
          var blnIsExsts = false
          var blnChek4RemQtyFound = true
          if (!_masterList.map(ele => ele.avg).contains(exArtEle.avg) && exArtEle.tid != -1) _masterList.prepend(exArtEle)
         
          /* loop through each master list to check whether exchangeable article exists in master list.*/
          _masterList.foreach(masArt => {
            log.info("inside autoexchange art exchange update process" + masArt.avg)
            /*  UPDATE  BLOCK */
            /*check exchangeable article in master list.If exists update the wish qty*/
            if (exArtEle.avg == masArt.avg) {
              log.info("ArtExchangeStas: source art: " + selectedArt.avg + " => target art: " + masArt.avg)
              blnIsExsts = true
              /*qc17778 */
              if (masArt.dcEntities.filter(_.remQty == 0).size > 0) {
                selDCLb.foreach(selDCEle => {
                  masArt.dcEntities.foreach(exDCEle => {
                    var dcAllocationQty = 0f
                    if (exArtEle.dcEntities.filter(_.dcno == selDCEle.dcno).size > 0) dcAllocationQty = exArtEle.dcEntities.filter(_.dcno == selDCEle.dcno).head.exDCAllocate
                    if(isFromBBD) exDCEle.remQty = UFMUtils.roundQtyToMoqBasedonPerc(exDCEle.remQty, exDCEle.moq, exDCEle.orderFactor, selectedArt.reqPerc)
                    if (selDCEle.dcno == exDCEle.dcno && dcAllocationQty > 0f && (exDCEle.remQty == 0 || exDCEle.remQty < dcAllocationQty)) {
                      blnChek4RemQtyFound = false
                      log.info("Remaining qty exists. Consider stock from future orders for exchange")
                    }
                  })
                })
              }

              if (blnChek4RemQtyFound) {
                selDCLb.foreach(selDCEle => {
                  masArt.dcEntities.foreach(exDCEle => {
                    var dcExchdWish = 0f
                    var dcRemQty = exDCEle.remQty
                    dcRemQty = UFMUtils.roundQtyToMoqBasedonPerc(dcRemQty, exDCEle.moq, exDCEle.orderFactor, selectedArt.reqPerc)                   
                     
                    var dcAllocationQty = 0f
                    if (isFromBBD && selDCEle.dcno == exDCEle.dcno) 
                      {
                      val exdc = exArtEle.dcEntities.filter(_.dcno == selDCEle.dcno).head
                      if(exdc.exDCAllocate >0){
                      /* setting only gre orders and orderst map to the existing article in the main list*/                      
                      /*exDCEle.orderList.clear(); exDCEle.ordStMap.clear()
                      exDCEle.orderList = exdc.orderList
                      exDCEle.ordStMap = exdc.ordStMap*/
                      exDCEle.remQty = exdc.remQty
                     // dcRemQty = if( exdc.remQty > exdc.exDCAllocate) exdc.exDCAllocate else exdc.exDCAllocate
                      dcRemQty = UFMUtils.roundQtyToMoqBasedonPerc(dcRemQty, exDCEle.moq, exDCEle.orderFactor, selectedArt.reqPerc)                   
                    
                     // dcRemQty = exdc.remQty
                      dcAllocationQty = exdc.exDCAllocate
                      }
                      }
                    else if(selDCEle.dcno == exDCEle.dcno){
                      val exdc = exArtEle.dcEntities.filter(_.dcno == selDCEle.dcno).head
                      dcAllocationQty = exdc.exDCAllocate
                    }
                    if (selDCEle.dcno == exDCEle.dcno && dcAllocationQty > 0f) {
                      val selArtQapStores = selDCEle.stEntities.filter(_.quantityGap < 0).map(_.sid)
                      val exArtStores = exDCEle.stEntities.map(_.sid)
                      selArtQapStores.foreach(ele => {
                        if (!exArtStores.contains(ele)) storesMisMatched = true
                      })
                      var _1moqqty = selArtQapStores.size * exDCEle.moq
                      val salst = selDCEle.stEntities.filter(_.artDistPerct > 0)
                      val exalst = exDCEle.stEntities.filter { esa => salst.filter { _.sid == esa.sid }.size > 0 }
                      //do 1moq first
                      log.info("dcAllocationQty before 1moq " + dcAllocationQty)
                      if (dcAllocationQty <= _1moqqty || isFromBBD)
                        exalst.foreach { ex =>
                          salst.filter(a => (a.sid == ex.sid && a.exArtTempWishQty > 0)).foreach { selStEle =>
                            var tmpWishQty = calExArtStoreQty(exDCEle, selDCEle, selStEle, selStEle.artDistPerct,
                              dcAllocationQty, exDCEle.moq, exDCEle.orderFactor, dcRemQty, true)
                            masArt.isArtExchange_=(true)
                            masArt.isExchangeDone_=(false)
                            dcAllocationQty = dcAllocationQty - tmpWishQty._1
                            dcRemQty = tmpWishQty._2
                            artLevelAssigQty += tmpWishQty._1
                            dcLevelAssigQty += tmpWishQty._1
                            assignValues(ex, selStEle, tmpWishQty)
                            //                            selStEle.wishQty_=(selStEle.wishQty1+selStEle.wishQty2+selStEle.wishQty3+selStEle.wishQty4)
                            //                      println(ex.wishQty1+" "+selStEle.wishQty1+" "+selStEle.assQty1+" "+dcRemQty)
                          }
                        }
                      log.info("dcAllocationQty after 1moq " + dcAllocationQty)
                      /* distribute for from higher percentage  */
                      selDCEle.stEntities.sortBy(_.artDistPerct).reverse.foreach(selStEle => {

                        exDCEle.stEntities.foreach(exchangeStEle => {
                          /*for BBD flow when two articles excahnging to same sgnr target article we have to distingusih stores so setting dist % to store entity */
                           if(isFromBBD && selStEle.sid == exchangeStEle.sid){
                           exchangeStEle.artDistPerct_=(selStEle.artDistPerct)
                          }

                          /*compare selected article store sid and wishQty greater than zero with the exchangeable articles */
                          if (selStEle.exArtTempWishQty > 0 && selStEle.sid == exchangeStEle.sid) {

                            /* Participated in article exchange as exchangable /chaild. */
                            masArt.isArtExchange_=(true)
                            masArt.isExchangeDone_=(false)
                            masArt.setChangeType(StateChangeType.UPDATE)
                            /* calculate the store with qty for the exchangeble article based on the wish percentage of original/selected article to be replaced */
                            var tmpWishQty = calExArtStoreQty(exDCEle, selDCEle, selStEle, selStEle.artDistPerct, dcAllocationQty, exDCEle.moq, exDCEle.orderFactor, dcRemQty, dcExchdWish = dcExchdWish, isFromBBD=isFromBBD)
                            log.info(" source art: " + selectedArt.avg + " update=> target artNr:" + masArt.avg + "  selStEle.artDistPerct:" + selStEle.artDistPerct + " selStEle.sid: " + selStEle.sid + " dcRemQty:" + dcRemQty + " tmpWishQty: " + tmpWishQty + " exDCEle.moq:" + exDCEle.moq + " exDCEle.orderFactor:" + exDCEle.orderFactor + " exDCEle.exDCAllocate:" + dcAllocationQty)
                            dcRemQty = tmpWishQty._2
                            artLevelAssigQty += tmpWishQty._1
                            dcLevelAssigQty += tmpWishQty._1
                            assignValues(exchangeStEle, selStEle, tmpWishQty)
                            dcExchdWish += tmpWishQty._1
                          } // end of sid Comparison
                        }) // end of exDCEle.stEntities.foreach
                      }) // end of selDCEle.stEntities.foreach
                      if (dcAllocationQty > 0 && dcLevelAssigQty > dcAllocationQty && (dcLevelAssigQty - dcAllocationQty >= exDCEle.moq) && !isFromBBD) {
                        //                        println("---came into rollback -- dcAllocationQty,dcLevelAssigQty " + dcAllocationQty + "," + dcLevelAssigQty)
                        val diff = dcLevelAssigQty - dcAllocationQty
                        var rem = rollbackExcesswish(diff, exDCEle, selDCEle)
                        if (rem > 0) log.info(" ArtExch: remaing excess allocated wish that is unable to remove from target art: " + rem)
                        artLevelAssigQty -= diff - rem
                        dcLevelAssigQty -= diff - rem
                        dcRemQty += diff
                      }
                      exDCEle.tmpDCExAllocate_=(dcLevelAssigQty)
                      dcLevelAssigQty = 0f

                    } // end of dcno Comparison

                  }) // end of exArtEle.dcEntities.foreach
                }) // end of existingDCLb.foreach         

                /*set the article level temporary allocated qty for selected article and existing article to  further use*/
                selectedArt.tmpExAllocate_=(selectedArt.tmpExAllocate + artLevelAssigQty)
                masArt.tmpExAllocate_=(artLevelAssigQty)
              } // end of Remaining stock check  
            } // end of article Comparison with master list
          }) // end of  _masterList.foreach

          /*  ADD BLOCK */
          /*if article not existing in master list append the exchange article */
          if (!blnIsExsts) {
            /* Participated in article exchange as exchangable /chaild. */
            log.info("inside autoexchange art exchange insert process" + exArtEle.avg)
            exArtEle.isArtExchange_=(true)
            exArtEle.isExchangeDone_=(false)
            exArtEle.setChangeType(StateChangeType.ADD)
            log.info("ArtExchangeStas: source art: " + selectedArt.avg + " => target art: " + exArtEle.avg)
            selDCLb.foreach(selDCEle => {

              exArtEle.dcEntities.foreach(exDCEle => {
                var dcExchdWish = 0f
                var dcRemQty = exDCEle.remQty
                var dcAllocationQty = exDCEle.exDCAllocate
                if (selDCEle.dcno == exDCEle.dcno && dcAllocationQty > 0) {
                  val selArtQapStores = selDCEle.stEntities.filter(_.quantityGap < 0).map(_.sid)
                  val exArtStores = exDCEle.stEntities.map(_.sid)
                  selArtQapStores.foreach(ele => {
                    if (!exArtStores.contains(ele)) storesMisMatched = true
                  })

                  var _1moqqty = selArtQapStores.size * exDCEle.moq
                  val salst = selDCEle.stEntities.filter(_.artDistPerct > 0)
                  val exalst = exDCEle.stEntities.filter { esa => salst.filter { _.sid == esa.sid }.size > 0 }
                  //do 1moq first
                  log.info("dcAllocationQty before 1moq " + dcAllocationQty)
                  if (dcAllocationQty <= _1moqqty)
                    exalst.foreach { ex =>
                      salst.filter(a => (a.sid == ex.sid && a.exArtTempWishQty > 0)).foreach { selStEle =>
                        var tmpWishQty = calExArtStoreQty(exDCEle, selDCEle, selStEle, selStEle.artDistPerct,
                          dcAllocationQty, exDCEle.moq, exDCEle.orderFactor, dcRemQty, true)
                        exArtEle.isArtExchange_=(true)
                        exArtEle.isExchangeDone_=(false)
                        dcAllocationQty = dcAllocationQty - tmpWishQty._1
                        dcRemQty = tmpWishQty._2
                        artLevelAssigQty += tmpWishQty._1
                        dcLevelAssigQty += tmpWishQty._1
                        assignValues(ex, selStEle, tmpWishQty)
                        //                      println(ex.wishQty1+" "+selStEle.wishQty1+" "+dcRemQty)
                      }
                    }
                  /* distribute for heighter */
                  selDCEle.stEntities.sortBy(_.artDistPerct).reverse.foreach(selStEle => {
                    exDCEle.stEntities.foreach(exchangeStEle => {
                      /*compare store sid and wishQty greater than zero */
                      if (selStEle.exArtTempWishQty > 0 && selStEle.sid == exchangeStEle.sid) {

                        /* calculate the store with qty for the exchangeble article based on the wish percentage of original/selected article to be replaced */
                        var tmpWishQty = calExArtStoreQty(exDCEle, selDCEle, selStEle, selStEle.artDistPerct, dcAllocationQty, exDCEle.moq, exDCEle.orderFactor, dcRemQty, dcExchdWish = dcExchdWish)

                        log.info(" source art: " + selectedArt.avg + "  add=> taret Article:" + exArtEle.avg + " selStEle.artDistPerct:" + selStEle.artDistPerct + " selStEle.sid: " + selStEle.sid + " dcRemQty:" + dcRemQty + " tmpWishQty: " + tmpWishQty + " exDCEle.moq:" + exDCEle.moq + " exDCEle.orderFactor:" + exDCEle.orderFactor + " exDCEle.exDCAllocate:" + dcAllocationQty)
                        dcRemQty = tmpWishQty._2
                        artLevelAssigQty += tmpWishQty._1
                        dcLevelAssigQty += tmpWishQty._1
                        assignValues(exchangeStEle, selStEle, tmpWishQty)
                        dcExchdWish += tmpWishQty._1
                      } // end of sid Comparison
                    }) // end of exDCEle.stEntities.foreach
                  }) // end of selDCEle.stEntities.foreach
                  if (dcAllocationQty > 0 && dcLevelAssigQty > dcAllocationQty && (dcLevelAssigQty - dcAllocationQty >= exDCEle.moq)) {
                    //                    println("---came into rollback -- dcAllocationQty,dcLevelAssigQty " + dcAllocationQty + "," + dcLevelAssigQty)
                    val diff = dcLevelAssigQty - dcAllocationQty
                    var rem = rollbackExcesswish(diff, exDCEle, selDCEle)
                    if (rem > 0) log.info(" ArtExch: remaing excess allocated wish that is unable to remove from target art: " + rem)
                    artLevelAssigQty -= diff - rem
                    dcLevelAssigQty -= diff - rem
                    dcRemQty += diff
                  }
                  exDCEle.tmpDCExAllocate_=(dcLevelAssigQty)
                  dcLevelAssigQty = 0f
                } // end of dcno Comparison
              }) // end of exArtEle.dcEntities.foreach
            }) // end of existingDCLb.foreach

            selectedArt.tmpExAllocate_=(selectedArt.tmpExAllocate + artLevelAssigQty)
            exArtEle.tmpExAllocate_=(artLevelAssigQty)

            /* Prepend to the new list to the existing list of articles */
            _masterList.prepend(exArtEle)
          } // end of  if(!blnIsExsts)
        }) // end of  exArtLb.foreach

        /* call evaluation after store level wish qty completed */
        _masterList.toList.foreach(ele => ele.evaluateCalcFields())

        val tourlist = RootApp.getSplitAndexcludeToursList(puar)
        val tourmap = if (tourlist(0)) RootApp.getStoreTourList(puar)
          .filter(p => (p._2.productIterator.toList).count { x => x == 1 } > 0)
        else null

        /* call doRunCalcRoutine after assigning the assigned qty*/
        _masterList.toList.foreach(artEle => {
          val changeType = artEle.getChangeType
          if (!artEle.isExchangeDone) {
            artEle.isExchangeDone = true
            changeType match {
              case StateChangeType.ADD => {
                artEle.dcEntities.foreach(dcELe => {
                  (dcELe.tmpDCExAllocate) > 0 match {
                    case true => {
                      dcELe.assQty_=(dcELe.tmpDCExAllocate)
                      artEle.doRunCalcRoutine(artEle.DC, calcRoutine, dcELe.dcno, tourlist = tourlist, tourmap = tourmap)
                      dcELe.tmpDCExAllocate = 0
                    }
                    case _ => /* if allocation not done from the given DC*/
                  }
                })

                artEle.assQty_=(artEle.tmpExAllocate)
                artEle.doRunCalcRoutine(artEle.ARTICLE, calcRoutine, tourlist = tourlist, tourmap = tourmap)
                artEle.evaluateCalcFields()
              }
              case StateChangeType.UPDATE => {
                artEle.dcEntities.foreach(dcELe => {
                  (dcELe.tmpDCExAllocate) > 0 match {
                    case true => {
                      dcELe.assQty_=(dcELe.assQty + dcELe.tmpDCExAllocate)
                      artEle.doRunCalcRoutine(artEle.DC, calcRoutine, dcELe.dcno, tourlist = tourlist, tourmap = tourmap,reqPerc =calcRoutine.reqPerc,isFromBBD=isFromBBD,isFromAutoExport =isFromAutoExport)
                      dcELe.tmpDCExAllocate = 0
                    }
                    case _ => /* if allocation not done from the given DC*/
                  }

                })

                artEle.assQty_=(artEle.assQty + artEle.tmpExAllocate)
                //              artEle.doRunCalcRoutine(artEle.ARTICLE, calcRoutine)
                artEle.evaluateCalcFields()
              }
              case _ => {}
            } // end of match 
          } // end of if
        }) // end of  _masterList.toList.foreach 

        log.info(" Before assigned at art level => selectedArt.assQty:" + selectedArt.assQty + " selectedArt.tmpExAllocate:" + selectedArt.tmpExAllocate)
        if (storesMisMatched) log.info("Stores are mismatched for the selected article and targeted article")
        /* after recalculating the assigned qty for selected article call the doRunCalcRoutine at article level */
        //var tmpDiffAssign = if ( (selectedArt.assQty - selectedArt.tmpExAllocate ) >= 0 ) selectedArt.assQty - selectedArt.tmpExAllocate else 0

        selectedArt.dcEntities.foreach(dcELe => {
          var tmpDiffAssign = if ((dcELe.assQty - dcELe.wishQty) >= 0) dcELe.wishQty else dcELe.assQty
          dcELe.assQty_=(tmpDiffAssign)
          selectedArt.doRunCalcRoutine(selectedArt.DC, calcRoutine, dcELe.dcno, tourlist = tourlist, tourmap = tourmap)
        })

        var tmpDiffAssign = if ((selectedArt.assQty - selectedArt.wishQty) >= 0) selectedArt.wishQty else selectedArt.assQty
        selectedArt.assQty_=(tmpDiffAssign)

        selectedArt.doRunCalcRoutine(selectedArt.ARTICLE, calcRoutine, tourlist = tourlist, tourmap = tourmap)
        selectedArt.evaluateCalcFields()

        isAdded = true
      } //end of null check

    } catch {
      case e: Exception => {
        log.error("Add article operation is failed, reason:", e)
      }
    } //end of try
    log.info(s"${RootAppConstants.TRANS_END} addExcahngeArticles for autoexchange process ended.")
    log.info("size of matched master list" + _masterList.filter( ele =>exArtLb.map(_.avg).contains(ele.avg)).size)
    var finalList = ListBuffer[StockAssignArticleEntity]()
    if(exArtLb.size > 0) finalList = masterList.filter( ele =>exArtLb.map(_.avg).contains(ele.avg))
      
    (isAdded, finalList)
  } //end of addExcahngeArticles

  def calExArtStoreQty(exdc: StockAssignDCEntity, seldc: StockAssignDCEntity, st: StockAssignStoreEntity, artDistPerct: Float,
                       allocatedQty: Float, dcMoq: Float, dcMoqFactor: Boolean, dcRemQty: Float, isMoq: Boolean = false,
                       dcExchdWish: Float = 0f,isFromBBD:Boolean=false): (Float, Float, Float, Float, Float, Float) = {
    var calResult = 0f
    var dcqty = dcRemQty
    calResult = (allocatedQty * artDistPerct) / 100
    /*
     * implementing moq factor for the entered Qty 
     */
    if (dcMoqFactor && calResult > 0) {
      calResult = UFMUtils.getRounded2MOQNew(calResult, dcMoq, dcMoqFactor)
      log.debug("calExArtStoreQty# after moq implement =>  :" + calResult)
    } else if (calResult > 0 && calResult < dcMoq) {
      calResult = dcMoq
      log.debug(" calExArtStoreQty# else after moq :" + calResult)
    }
    /*rouding up the result value */
    calResult = ceil(calResult).toFloat
    if (exdc.moq == seldc.moq || exdc.moq == 1) {
      var diff = (st.wishQty1 + st.wishQty2 + st.wishQty3 + st.wishQty4) - st.assQty
      if (calResult > diff) calResult = (diff)
      else if(diff-calResult==1 && allocatedQty-(dcExchdWish+calResult)==1)calResult=calResult+1
    }
    var tmpQty = calResult
    if (dcRemQty >= tmpQty) dcqty = dcqty - tmpQty
    else if(isFromBBD && dcRemQty<=tmpQty)
    {
      tmpQty = dcRemQty
      dcqty = dcqty - tmpQty
      tmpQty = UFMUtils.getCeiled2MOQ(tmpQty, dcMoq, dcMoqFactor)
      
    }
    else {
      /*QC18408*/
      if (dcRemQty >= exdc.moq) {
        tmpQty = dcRemQty
        dcqty = 0
      } else {
        //        if (dcqty != 0 && dcqty > 0) st.wishQty1_=(selStEle.wishQty1 + tmpWishQty)
        tmpQty = 0
      }

    }

    var t1 = 0f
    var t2 = 0f
    var t3 = 0f
    var t4 = 0f
    var sptMap = Map(1 -> (st.wishQty1 - st.assQty1), 2 -> (st.wishQty2 - st.assQty2), 3 -> (st.wishQty3 - st.assQty3), 4 -> (st.wishQty4 - st.assQty4)).filter(_._2 > 0)

    //do onemoq first
    var tobeQty = 0f
    if (isMoq) {
      tobeQty = sptMap.size * dcMoq
      tobeQty = if (tmpQty >= tobeQty) tobeQty else tmpQty
      dcqty = dcRemQty - tobeQty
    }
    for (a <- sptMap if (isMoq && tobeQty > 0)) {
      a._1 match {
        case 1 => {
          t1 = dcMoq; tobeQty = tobeQty - dcMoq
        }
        case 2 => {
          t2 = dcMoq; tobeQty = tobeQty - dcMoq
        }
        case 3 => {
          t3 = dcMoq; tobeQty = tobeQty - dcMoq
        }
        case 4 => {
          t4 = dcMoq; tobeQty = tobeQty - dcMoq
        }
      }
    }

    var tSptQty = sptMap.foldLeft(0f)((a, b) => a + b._2)
    var rQty = tmpQty
    for (a <- sptMap if (tmpQty > 0 && !isMoq)) {

      val stpF = (a._2 / tSptQty) * 100
      var crem = 0f
      var fStk = (tmpQty * stpF / 100)
      if (dcMoqFactor && fStk > 0) {
        crem = UFMUtils.getRounded2MOQNew(fStk, dcMoq, dcMoqFactor)
        log.debug(" after moq implement =>  :" + crem)
      } else if (fStk > 0 && fStk < dcMoq) {
        crem = dcMoq
        log.debug(" else after moq :" + crem)
      } else {
        crem = fStk
      }

      a._1 match {
        case 1 => {
          t1 = crem
          rQty = rQty - crem

        }
        case 2 => {

          t2 = crem
          rQty = rQty - crem
        }
        case 3 => {

          t3 = crem
          rQty = rQty - crem
        }
        case 4 => {

          t4 = crem
          rQty = rQty - crem
        }
      }

    }
    for (a <- sptMap if (rQty > 0 && !isMoq)) {

      a._1 match {
        case 1 => {
          if (rQty >= dcMoq) {
            t1 = t1 + dcMoq
            rQty = rQty - dcMoq
          } else {
            t1 = t1 + rQty
            rQty = 0
          }

        }
        case 2 => {
          if (rQty >= dcMoq) {
            t2 = t2 + dcMoq
            rQty = rQty - dcMoq
          } else {
            t2 = t2 + rQty
            rQty = 0
          }
        }
        case 3 => {
          if (rQty >= dcMoq) {
            t3 = t3 + dcMoq
            rQty = rQty - dcMoq
          } else {
            t3 = t3 + rQty
            rQty = 0
          }
        }
        case 4 => {
          if (rQty >= dcMoq) {
            t4 = t4 + dcMoq
            rQty = rQty - dcMoq
          } else {
            t4 = t4 + rQty
            rQty = 0
          }
        }
      }

    }
    var spt = ListMap(Map(1 -> t1, 2 -> t2, 3 -> t3, 4 -> t4).filter(_._2 > 0).toSeq.sortBy(_._2): _*)
    var diff = (t1 + t2 + t3 + t4) - tmpQty
    var extraWish = (t1 + t2 + t3 + t4) - tSptQty
    if (extraWish > 0) dcqty = dcqty + extraWish
    val canReduce = if (dcExchdWish + (t1 + t2 + t3 + t4) > allocatedQty) true else false

    for (a <- spt if ((diff > 0 || (extraWish > 0 && canReduce)) && !isMoq)) {

      a._1 match {
        case 1 => {
          if (diff >= dcMoq || extraWish >= dcMoq) {
            t1 = t1 - dcMoq
            diff = diff - dcMoq
            if (extraWish > 0 && t1 > dcMoq) extraWish = extraWish - dcMoq
          } else {
            t1 = t1 - diff
            if (extraWish > 0 && extraWish < dcMoq && t1 > dcMoq) { t1 = t1 - dcMoq; extraWish = 0 }
            diff = 0;
          }

        }
        case 2 => {
          if (diff >= dcMoq || extraWish >= dcMoq) {
            t2 = t2 - dcMoq
            diff = diff - dcMoq
            if (extraWish > 0 && t2 > dcMoq) extraWish = extraWish - dcMoq
          } else {
            t2 = t2 - diff
            diff = 0;
            if (extraWish > 0 && extraWish < dcMoq && t2 > dcMoq) { t2 = t2 - dcMoq; extraWish = 0 }
          }
        }
        case 3 => {
          if (diff >= dcMoq || extraWish >= dcMoq) {
            t3 = t3 - dcMoq
            diff = diff - dcMoq
            if (extraWish > 0 && t3 > dcMoq) extraWish = extraWish - dcMoq
          } else {
            t3 = t3 - diff
            diff = 0
            if (extraWish > 0 && extraWish < dcMoq && t3 > dcMoq) { t3 = t3 - dcMoq; extraWish = 0 }
          }
        }
        case 4 => {
          if (diff >= dcMoq || extraWish >= dcMoq) {
            t4 = t4 - dcMoq
            diff = diff - dcMoq
            if (extraWish > 0 && t4 > dcMoq) extraWish = extraWish - dcMoq
          } else {
            t4 = t4 - diff
            diff = 0
            if (extraWish > 0 && extraWish < dcMoq && t4 > dcMoq) { t4 = t4 - dcMoq; extraWish = 0 }
          }
        }
      }

    }

    ((t1 + t2 + t3 + t4), dcqty, t1, t2, t3, t4)
  } //calExArtStoreQty

  //set store wishes for source & target articles after calculation
  //this block of code is moved to 1 place as it is using multiple times while exchange
  def assignValues(exchangeStEle: StockAssignStoreEntity, selStEle: StockAssignStoreEntity, tmpWishQty: (Float, Float, Float, Float, Float, Float)) {
    /* For exchangable Article store level wish qty handling */
    exchangeStEle.wishQty1_=(exchangeStEle.wishQty1 + tmpWishQty._3)
    exchangeStEle.wishQty2_=(exchangeStEle.wishQty2 + tmpWishQty._4)
    exchangeStEle.wishQty3_=(exchangeStEle.wishQty3 + tmpWishQty._5)
    exchangeStEle.wishQty4_=(exchangeStEle.wishQty4 + tmpWishQty._6)

    /* selected article wish to be  deducted as it is replaced with  another article/articles qty */
    var tmpDiff1 = if (selStEle.wishQty1 > tmpWishQty._3) selStEle.wishQty1 - tmpWishQty._3 else 0
    var tmpDiff2 = if (selStEle.wishQty2 > tmpWishQty._4) selStEle.wishQty2 - tmpWishQty._4 else 0
    var tmpDiff3 = if (selStEle.wishQty3 > tmpWishQty._5) selStEle.wishQty3 - tmpWishQty._5 else 0
    var tmpDiff4 = if (selStEle.wishQty4 > tmpWishQty._6) selStEle.wishQty4 - tmpWishQty._6 else 0
    if (tmpWishQty._1 != 0) {
      if (tmpDiff1 >= selStEle.assQty1) selStEle.wishQty1_=(tmpDiff1)
      else if (selStEle.assQty1 > 0) selStEle.wishQty1_=(selStEle.assQty1)
      else selStEle.wishQty1_=(tmpDiff1)

      if (tmpDiff2 >= selStEle.assQty2) selStEle.wishQty2_=(tmpDiff2)
      else if (selStEle.assQty2 > 0) selStEle.wishQty2_=(selStEle.assQty2)
      else selStEle.wishQty2_=(tmpDiff2)

      if (tmpDiff3 >= selStEle.assQty3) selStEle.wishQty3_=(tmpDiff3)
      else if (selStEle.assQty3 > 0) selStEle.wishQty3_=(selStEle.assQty3)
      else selStEle.wishQty3_=(tmpDiff3)

      if (tmpDiff4 >= selStEle.assQty4) selStEle.wishQty4_=(tmpDiff4)
      else if (selStEle.assQty4 > 0) selStEle.wishQty4_=(selStEle.assQty4)
      else selStEle.wishQty4_=(tmpDiff4)
    }
  }

  def rollbackExcesswish(diffQty: Float, exDCEle: StockAssignDCEntity, selDCEle: StockAssignDCEntity): Float = {

    val stlst = exDCEle.stEntities.filter(st => (st.wishQty1 + st.wishQty2 + st.wishQty3 + st.wishQty4) > 0).sortBy { st => -(st.wishQty1 + st.wishQty2 + st.wishQty3 + st.wishQty4) }
    val dcMoq = exDCEle.moq
    var diff = diffQty

    stlst.foreach { st =>
      val selst: StockAssignStoreEntity = selDCEle.stEntities.filter { x => x.sid == st.sid }.headOption match {
        case Some(s) => s
        case _ =>
          log.info("ArtExch: store not match while rollback extra wish , new store entity is created:" + st.sid)
          StockAssignStoreEntity(exDCEle.dcno, st.sid, false, st.storeName,
            st.wishQty1, st.wishQty2, st.wishQty3, st.wishQty4, st.assQty1, st.assQty2, st.assQty3, st.assQty4,
            st.quantityGap, st.hier_lfd, -1, -1, -1, 0f)
      }

      var sptMap = Map(1 -> (st.wishQty1 - st.assQty1), 2 -> (st.wishQty2 - st.assQty2), 3 -> (st.wishQty3 - st.assQty3), 4 -> (st.wishQty4 - st.assQty4)).filter(_._2 > 0)

      for (a <- sptMap if (diff > 0)) {
        var isdone = false
        a._1 match {
          case 1 => {
            if (diff >= dcMoq) {
              st.wishQty1_=(st.wishQty1 - dcMoq)
              if (dcMoq == 1) selst.wishQty1_=(selst.wishQty1 + dcMoq)
              diff = diff - dcMoq
            } else {
              st.wishQty1_=(st.wishQty1 - dcMoq)
              if (dcMoq == 1) selst.wishQty1_=(selst.wishQty1 + dcMoq)
              diff = 0
            }
            isdone = true
          }
          case 2 => if (!isdone) {
            if (diff >= dcMoq) {
              st.wishQty2_=(st.wishQty2 - dcMoq)
              if (dcMoq == 1) selst.wishQty2_=(selst.wishQty2 + dcMoq)
              diff = diff - dcMoq
            } else {
              st.wishQty2_=(st.wishQty2 - dcMoq)
              if (dcMoq == 1) selst.wishQty2_=(selst.wishQty2 + dcMoq)
              diff = 0
            }
            isdone = true
          }
          case 3 => if (!isdone) {
            if (diff >= dcMoq) {
              st.wishQty3_=(st.wishQty3 - dcMoq)
              if (dcMoq == 1) selst.wishQty3_=(selst.wishQty3 + dcMoq)
              diff = diff - dcMoq
            } else {
              st.wishQty3_=(st.wishQty3 - dcMoq)
              if (dcMoq == 1) selst.wishQty3_=(selst.wishQty3 + dcMoq)
              diff = 0
            }
            isdone = true
          }
          case 4 => if (!isdone) {
            if (diff >= dcMoq) {
              st.wishQty4_=(st.wishQty4 - dcMoq)
              if (dcMoq == 1) selst.wishQty4_=(selst.wishQty4 + dcMoq)
              diff = diff - dcMoq
            } else {
              st.wishQty4_=(st.wishQty4 - dcMoq)
              if (dcMoq == 1) selst.wishQty4_=(selst.wishQty4 + dcMoq)
              diff = 0
            }
            isdone = true
          }
        }

      }
    }

    diff
  }
}