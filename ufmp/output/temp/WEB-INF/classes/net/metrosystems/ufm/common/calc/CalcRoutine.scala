package net.metrosystems.ufm.common.calc

import java.text.SimpleDateFormat
import java.util.Date
import scala.annotation.serializable
import scala.collection.Map
import scala.collection.immutable.HashMap
import scala.math.{ abs, pow, round }
import scala.util.control.Breaks.{ break, breakable }
import net.metrosystems.ufm.common.util.UFMUtils
import scala.collection.mutable.ListBuffer
import scala.collection.immutable.ListMap
import net.metrosystems.base.util.UFMLogger.log

@serializable
object CalcRoutine {
  var avg = ArtVarGeb(845650, 1, 1)
  var cr = new CalcRoutine()
  // var st3 = CalcStoreEntity(5099, false, 10, 0, 0, 0, 0, 10, 0, 0, 0, 0, 0, 39001, 52007279)
  // var st4 = CalcStoreEntity(5100, false, 20, 0, 0, 0, 0, 20, 0, 0, 0, 0, 0, 39001, 52007279)
  var dtFormat = new SimpleDateFormat("dd.mm.yyyy")

  var lstOrder35962 = List(
    CalcOrderEntity(41015694, dtFormat.parse("16.06.2015"), 300, 301.5f, 312.5f, 0f, 1111, 35962),
    CalcOrderEntity(41015931, dtFormat.parse("17.06.2015"), 100, 40, 109, 0, 1111, 35962),
    CalcOrderEntity(41015381, dtFormat.parse("15.06.2015"), 240, 295.3f, 294, 0, 1111, 35962),
    CalcOrderEntity(41015423, dtFormat.parse("15.06.2015"), 100, 133.9f, 135.2f, 0, 1111, 35962),
    CalcOrderEntity(41015424, dtFormat.parse("15.06.2015"), 100, 82.9f, 80.7f, 0, 1111, 35962)
    )
    
//41001248, 41001611, 41001374     

  var lstOrder57777 = List(
    CalcOrderEntity(52007413, dtFormat.parse("30.06.2013"), 300, 0, 290, 0, 43401, 57777),
    CalcOrderEntity(52007355, dtFormat.parse("30.06.2013"), 300, 360, 410, 0, 43401, 57777) //    CalcOrderEntity(1003, dtFormat.parse("10.03.2012"), 300, 0, 60, 240, 1111, 42200)
    )

  var lstStores1 = List(
    CalcStoreEntity(7001, false, 20, 0, 0, 0, 0, 20, 20, 0, 0, 0, 0, 35962, 41092140),
    CalcStoreEntity(7009, false, 20, 0, 0, 0, 0, 20, 20, 0, 0, 0, 0, 35962, 41092140),
    CalcStoreEntity(7013, false, 20, 0, 0, 0, 0, 20, 20, 0, 0, 0, 0, 35962, 41092140),
    CalcStoreEntity(7016, false, 100, 0, 0, 0, 0, 100, 100, 0, 0, 0, 0, 35962, 41092140),
    CalcStoreEntity(7019, false, 40, 0, 0, 0, 0, 20, 40, 0, 0, 0, 0, 35962, 41092140),
    CalcStoreEntity(7021, false, 40, 0, 0, 0, 0, 0, 40, 0, 0, 0, 0, 35962, 41092140),
    CalcStoreEntity(7059, false, 20, 0, 0, 0, 0, 20, 20, 0, 0, 0, 0, 35962, 41092140))


  var lstStores2 = List(
    CalcStoreEntity(7061, false, 0, 0, 0, 0, 0, 152, 0, 0, 0, 0, 0, 35959, 52007279)
    )

  // wish and without wish Mixing
  var lstStores3 = List(
    CalcStoreEntity(5114, false, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 56666, 52007279),
    CalcStoreEntity(5134, false, 19, 19, 0, 0, 0, 20, 20, 0, 0, 0, 0, 56666, 52007279),
    CalcStoreEntity(5127, false, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 56666, 52007279),
    CalcStoreEntity(5129, false, 40, 40, 0, 0, 0, 50, 50, 0, 0, 0, 0, 56666, 52007279),
    CalcStoreEntity(5115, false, 10, 10, 0, 0, 0, 10, 10, 0, 0, 0, 0, 57777, 52007279),
    CalcStoreEntity(5117, false, 10, 10, 0, 0, 0, 10, 10, 0, 0, 0, 0, 57777, 52007279),
    CalcStoreEntity(5119, false, 10, 10, 0, 0, 0, 10, 10, 0, 0, 0, 0, 57777, 52007279))

  //without wish
  var lstStores4 = List(
    CalcStoreEntity(5114, false, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 56666, 52007279),
    CalcStoreEntity(5134, false, 0, 19, 0, 0, 0, 20, 20, 0, 0, 0, 0, 56666, 52007279),
    CalcStoreEntity(5127, false, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 56666, 52007279),
    CalcStoreEntity(5129, false, 0, 40, 0, 0, 0, 50, 50, 0, 0, 0, 0, 56666, 52007279),
    CalcStoreEntity(5115, false, 0, 10, 0, 0, 0, 10, 10, 0, 0, 0, 0, 57777, 52007279),
    CalcStoreEntity(5117, false, 0, 10, 0, 0, 0, 10, 10, 0, 0, 0, 0, 57777, 52007279),
    CalcStoreEntity(5119, false, 0, 10, 0, 0, 0, 10, 10, 0, 0, 0, 0, 57777, 52007279))

  //  var lstStores2 = List(st3, st4)
  //41015423
  var stBE1 = List(
    CalcStoreBaseEntity(7059, 20, 0, 0, 0))
  //41015424
  var stBE2 = List(
      
    CalcStoreBaseEntity(7016, 40, 0, 0, 0),
    CalcStoreBaseEntity(7019, 20, 0, 0, 0))
  //41015931
  var stBE3 = List(
    CalcStoreBaseEntity(7016, 20, 0, 0, 0),
    CalcStoreBaseEntity(7021, 20, 0, 0, 0))
  //41015981
  var stBE4 = List(
    CalcStoreBaseEntity(7001, 20, 0, 0, 0),
    CalcStoreBaseEntity(7009, 20, 0, 0, 0),
    CalcStoreBaseEntity(7013, 20, 0, 0, 0),
    CalcStoreBaseEntity(7016, 40, 0, 0, 0),
    CalcStoreBaseEntity(7019, 20, 0, 0, 0),
    CalcStoreBaseEntity(7021, 20, 0, 0, 0))

//    CalcStoreBaseEntity(5129, 0, 0, 0, 0))

  var stBE5 = List(
    CalcStoreBaseEntity(5115, 300, 0, 0, 0),
    CalcStoreBaseEntity(5117, 100, 0, 0, 0),
    CalcStoreBaseEntity(5119, 200, 0, 0, 0),
    CalcStoreBaseEntity(5114, 0, 0, 0, 0),
    CalcStoreBaseEntity(5134, 20, 0, 0, 0),
    CalcStoreBaseEntity(5127, 0, 0, 0, 0),
    CalcStoreBaseEntity(5129, 50, 0, 0, 0))

  var stBE6 = List(
    CalcStoreBaseEntity(5114, 0, 0, 0, 0),
    CalcStoreBaseEntity(5134, 28, 0, 0, 0),
    CalcStoreBaseEntity(5127, 0, 0, 0, 0),
    CalcStoreBaseEntity(5129, 26, 0, 0, 0))

  var ordStMap1 = HashMap[Long, List[CalcStoreBaseEntity]]()
  ordStMap1 = HashMap(41015423l -> stBE1, 41015424l -> stBE2, 41015931l -> stBE3, 41015381l -> stBE4)
//  var ordStMap2 = HashMap[Int, List[CalcStoreBaseEntity]]()
//  ordStMap2 = HashMap(41001611 -> stBE11)
//  var ordStMap3 = HashMap[Int, List[CalcStoreBaseEntity]]()
//  ordStMap3 = HashMap(41001374 -> stBE111)
//
//  var ordStMap4 = HashMap[Int, List[CalcStoreBaseEntity]]()
//  ordStMap4 = HashMap(52007279 -> stBE2, 52007355 -> stBE6)

  //  ordStMap += 1003->stBE1003

  var dc56666 = CalcDistributionEntity(0, 56666, 6, true, 0, 408, 0, Option(List()), Option(lstStores2), ordStMap1)
  var dc35962 = CalcDistributionEntity(0, 35962, 20, true, 260, 260, 77.80001f, Option(lstOrder35962), Option(lstStores1), ordStMap1)
  //  var dc42300 = CalcDistributionEntity(0, 42200, 10, true, 0, 0, 30, Option(lstOrder42200), Option(lstStores2), ordStMap2)
  var lstDC5xxxx = List(dc35962) //dc57777,
  var cbBase = CalcBaseEntity(ArtVarGeb(845650, 1, 1), dtFormat.parse("18.06.2015"), 260, 260, 71.80001f, lstDC5xxxx, 43351, 0, false, 0)
   
 
  /** To print the values, for testing */
  def printCalcEntity(cbe: CalcBaseEntity): Unit = {
    println("********************* CalcBaseEntity for ARTICLE:" + cbe.avg + "For SA: " + cbe.isSACalc + "****************************")
    println(" AVG:" + cbe.avg + "\t" + "\t" + cbe.wishQty + "\t" + cbe.distQty + "\t" + cbe.remQty + "\t" + cbe.orderNo + "\t" + cbe.suppNr + "\t" + cbe.ordTyp)
    cbe.distEntity.foreach(dc => {
      println("=============================================================================================")
      println("  DC:" + dc.dcNr + "  INFO: " + dc.moq + "\t" + dc.moqFlag + "\t" + dc.wishQty + "\t" + dc.distQty + "\t" + dc.remQty)
      dc.ordInfo.getOrElse(List()).foreach(ord => println("Dc level ord: " + ord.orderNo + "\t" + ord.deliveryDate + "\t" + ord.orderedStock + "\t" +  ord.assignedStock + "\t" + ord.physicalStock + "\t" + ord.remStock + "\t" + ord.dcNr))
      dc.storeInfo.getOrElse(List()).foreach(st => {
        println("   st: " + st.storeId + "\t" + st.wish + "\t" + st.dist + "\t" + st.dist1 + "\t" + st.dist2 + "\t" + st.dist3 + "\t" + st.dist4 + "\t" + st.orderNo)
      })
      for ((clcOrdId, lbCalcSpEnty) <- dc.ordStMap) {
        lbCalcSpEnty.foreach(split => println("   sp:" + clcOrdId + "\t" + split.storeId + "\t" + split.dist1 + "\t" + split.dist2 + "\t" + split.dist3 + "\t" + split.dist4))
      } //end of ordSt map iteration.
      var dcAssQty = dc.ordStMap.foldLeft(0f)((a, b) => a + b._2.foldLeft(0f)((c, d) => c + (d.dist1 + d.dist2 + d.dist3 + d.dist4)))
      println(" DC:" + dc.dcNr + " assQty:" + dcAssQty + " isCalcRequired:" + dc.isCalcRequired)
    })
  } //end of print operation

  def main(args: Array[String]) = {
    printCalcEntity(cbBase)
    cbBase = cr.doCalcForStore(cbBase)
    printCalcEntity(cbBase)

  }
   
}

@serializable
class CalcRoutine {
  
  var reqPerc = 0f

  /*
* This method is used to compute the article level distribution.
* if the store wish is not present then it will divided equally 
 * for all available DC's if store wish is present then it is 
 * divided based on the share % of the DC(i.e. sum of store 
 * wish for DC)   
 */
  //  !!!!!!!!!!! Tested with out DC distribution
  def doCalcForArticle(calcInputEntity: CalcBaseEntity, isAutoExpAllowed: Boolean = false,tourlist:ListBuffer[Boolean]=null,tourmap:Map[Int,(Int,Int,Int,Int)]=null,isNegativeDistAutoExp: Boolean = false, isBoxArtCal :Boolean = false,isArtExchange:Boolean = false,isZeroMoq:Boolean = false): CalcBaseEntity = {
    var cbEntity = calcInputEntity
    /**Only SA calculation true ,it clear the previous distribution */
    if (cbEntity.isSACalc) clearSADistribution(cbEntity)
    //DC Previous distribution
    var pDist = if (cbEntity.isSACalc) 0f else cbEntity.distEntity.foldLeft(0f)(_ + _.distQty)

    if (cbEntity.distQty >= 0 && cbEntity.distQty != pDist) {
      var distEntity = cbEntity.distEntity
      //Flag for push or pull distribution
      val pushDist = cbEntity.distQty - cbEntity.wishQty > 0
      //to Distribute quantity equally to all DC's
      var makeEqual = if (cbEntity.wishQty == 0) true else false
      //Changed for IM 20728170 
      //    if(cbEntity.remQty < 0 && cbEntity.remQty + pDist < cbEntity.distQty) {
      //      //set the value to previous distribution in case of negative value and the quantity 
      //      // not fitting to avoid negative quantity
      //       cbEntity.distQty =  pDist
      //    } else {
      cbEntity.remQty = cbEntity.remQty + distEntity.foldLeft(0f)(_ + _.distQty)
      if (cbEntity.distQty > cbEntity.remQty) cbEntity.distQty = cbEntity.remQty
      //The distribution to 0 in case of pull distribution
      if (cbEntity.distQty < pDist) {
        cbEntity.distEntity.foreach(dc => { dc.remQty = dc.remQty + dc.distQty; dc.distQty = 0f; pDist = 0f })
      }
      val isWishexist =(cbEntity.distEntity.filter(_.wishQty > 0).size>0)
      val dCount = cbEntity.distEntity.filter(_.remQty > 0).size
      //calculate the remaining quantity for the DC'S having wish > 0  and remaining qty > 0
      //QC 17872 article level distribution for multiple DC
      var wishQty = 0f
      if(cbEntity.isFromRecalc)cbEntity.distEntity.foreach(ele => wishQty = wishQty + (if (ele.wishQty > 0 && ele.remQty > 0)(if(ele.wishQty > ele.remQty) ele.remQty else ele.wishQty)else 0))
      else wishQty = cbEntity.distEntity.filter(a => a.wishQty > 0 && a.remQty > 0).foldLeft(0f)(_ + _.wishQty)
      
      //Changed the below logic for IM
      //balance quantity is used to compensate the quantity balance due to less remaining stock to other DCs
      
      var balanceQty = 0f
      var preDCsQty = 0f
      var isCalcDcReq = false
      /**check more than one DC, is SA , previous distribution should be >0 and wish is need then fulfill the wishes */
      if (dCount > 1 && cbEntity.isSACalc && getPrevDistForArt(cbEntity) > 0 && wishQty > 0) { balaceDcWishsQty(cbEntity); isCalcDcReq = true }
      cbEntity.distEntity.sortBy(-_.wishQty).foreach(dc => {
        var dEntity = dc
        //Do distribution only if the remaining stock is positive
        /**
         UFM-295
         MDLS stock = UFM stock = 0 in backend but in screen we have -12
         */
       // if (dc.remQty > 0) {
          /**calculation done in balaceDcWishsQty method, no need here*/
          if (!isCalcDcReq) {
            //the default factor is equal to all DCs
        /**
         UFM-295
         MDLS stock = UFM stock = 0 in backend but in screen we have -12
         */
            var dcF = if (cbEntity.remQty <= 0) 0f else 100 / dCount
            var dcS = dcF * (cbEntity.distQty - pDist) / 100
            var ordStMap = dEntity.ordStMap
            val moq = dEntity.moq
            val moqFlag = dEntity.moqFlag

            cbEntity.isFromRecalc match {
              case true => {
//                if (pushDist && dc.wishQty > 0) {
//                  val pushQty = cbEntity.distQty - pDist
//                  dcF = dc.wishQty * 100 / wishQty
//                  dcS = dcF * pushQty / 100
//                } else
                  
                  if (dc.wishQty > 0 && dc.remQty + dc.distQty > 0 && wishQty != 0) {
                  dcF = (if (dc.wishQty > dc.remQty) dc.remQty else dc.wishQty) * 100 / wishQty
                  dcS = dcF * (cbEntity.distQty - pDist) / 100
                }else if(!isNegativeDistAutoExp){
                  dcF=0;dcS=0
                }
                //in order not loose previously given quantity append previous distribution
                if(dcF!=0){
                dEntity.distQty = dEntity.distQty + getPossibleDist(dEntity.remQty, dcS + balanceQty, moq, moqFlag,isZeroMoq=isZeroMoq)
                 if (dcS > dEntity.remQty) balanceQty = balanceQty + (dcS - dEntity.remQty)
                }
              }
              case false => {
              if (pushDist && dc.wishQty > 0) {
              val pushQty = cbEntity.distQty - pDist
              dcF = dc.wishQty * 100 / wishQty
              dcS = dcF * pushQty / 100
            } else if (dc.wishQty > 0 && dc.remQty + dc.distQty > 0 && wishQty != 0) {
              dcF = dc.wishQty * 100 / wishQty
              dcS = dcF * (cbEntity.distQty - pDist) / 100
            }else if(isWishexist){
              dcF=0;dcS=0
            }
            //in order not loose previously given quantity append previous distribution
               var possibleDist = 0f
             if(isZeroMoq){
                if(dcS < 1){dEntity.moq=0.01.toFloat}
                possibleDist = dcS
              }else{
                possibleDist = if(!isBoxArtCal) getPossibleDist(dEntity.remQty, dcS + balanceQty, moq, moqFlag) else dcS }
            dEntity.distQty = dEntity.distQty + possibleDist
            
            if (dcS > dEntity.remQty) balanceQty = balanceQty + (dcS - dEntity.remQty)
              }
            }
          }
          /**In SA distribution, all the Dc's distribution is not exceed the remaining quantity*/
          if (cbEntity.isSACalc) { preDCsQty += dEntity.distQty; if (dEntity.remQty < preDCsQty) dEntity.distQty = dEntity.distQty - (preDCsQty - dEntity.remQty) }
          dEntity = if(tourlist!=null&& tourlist(0)) doCalcForSingleDCSplit(dEntity, cbEntity.isSACalc,cbEntity.isFromOMPrefSt,cbEntity.isKeyDist, isAutoExpAllowed = isAutoExpAllowed,tourlist,tourmap)
          else if(!isZeroMoq)doCalcForSingleDC(dEntity, cbEntity.isSACalc,cbEntity.isFromOMPrefSt,cbEntity.isKeyDist, isAutoExpAllowed = isAutoExpAllowed, isNegativeDistAutoExp=isNegativeDistAutoExp, isBoxArtCal=isBoxArtCal ,isArticleExchange=isArtExchange )
                    else doCalcForSingleDcZeroMoq(dEntity, cbEntity.isSACalc,cbEntity.isFromOMPrefSt,cbEntity.isKeyDist,isAutoExpAllowed = isAutoExpAllowed, isNegativeDistAutoExp=isNegativeDistAutoExp, isBoxArtCal=isBoxArtCal ,isArticleExchange=isArtExchange,isZeroMoq = isZeroMoq)          
                    dEntity.isCalcRequired = false
        //}
      })
      cbEntity.distEntity = distEntity
      cbEntity.distQty = cbEntity.distEntity.foldLeft(0f)(_ + _.distQty)
      cbEntity.remQty = distEntity.foldLeft(0f)(_ + _.remQty)
      //      }
    } else {
      cbEntity.distQty = cbEntity.distEntity.foldLeft(0f)(_ + _.distQty)
    }
    cbEntity
  }
        private def doCalcForSingleDcZeroMoq(calcDistEntity: CalcDistributionEntity, isSACalc: Boolean, flag: Boolean=false,isKey:Boolean=false, isAutoExpAllowed: Boolean = false,isNegativeDistAutoExp: Boolean = false,isFromBBD: Boolean =false,isFromAutoExport:Boolean= false,isBoxArtCal :Boolean = false,isArticleExchange:Boolean = false,isZeroMoq :Boolean = false): CalcDistributionEntity = {
  
    var iskey=isKey
    var isAllFactorDist = false
    var cbDistEntity = calcDistEntity
    var AssignedQty = cbDistEntity.distQty
    val moq = calcDistEntity.moq
    val moqFlag = calcDistEntity.moqFlag
    var isDecimal = false
    if(moq% 1 != 0){
            isDecimal=true
          }
          else{
            isDecimal=false
          }
    /* already distributed stores to be stored to distribute tto them only when dist qty is less than moq*/
    var alreadyDistStores = List[CalcStoreEntity]()
    log.info("inside docalcforSingleDc method")
    var lstStores = (isKey,flag) match {
      case (true,true)=> {var sl = calcDistEntity.storeInfo.getOrElse(List()).sortBy { x => -x.shareValue } ;sl.sortBy { x => x.BC } } 
      case (true,false)=> {calcDistEntity.storeInfo.getOrElse(List()).sortBy { x => -x.shareValue } }
      case (false,true)=> calcDistEntity.storeInfo.getOrElse(List()).sortBy { x => x.BC }
      case (false,false)=> calcDistEntity.storeInfo.getOrElse(List())
    }
    var remQtyZeroMoq = calcDistEntity.remQty
    var lstOrders = calcDistEntity.ordInfo.getOrElse(List())
    var ordAllStMap = cbDistEntity.ordStMap
    var prevDistToDC = getDistForDC(ordAllStMap,isZeroMoq)
    var isDiffDistribution = false
    cbDistEntity.distQty = if(!isBoxArtCal ==true && cbDistEntity.moq >= 1) getPossibleDist(cbDistEntity.remQty, cbDistEntity.distQty, moq, moqFlag) else cbDistEntity.distQty
    /*adjusting distribute quantity..when same group target is selected for the two different selected articles */
    if(!isFromAutoExport &&isFromBBD){
      cbDistEntity.storeInfo.getOrElse(List()).filter(_.dist1>0).foreach(ele=>{
        log.info("cbDistEntity.distQty--->" + cbDistEntity.distQty +" store with zero dist % already distributed qty"+ ele.dist1)
        cbDistEntity.distQty= cbDistEntity.distQty-ele.dist1
      })
    }
    
    val processed = isSACalc match {
      case true => cbDistEntity.distQty >= 0
      case false => cbDistEntity.distQty >= 0 && cbDistEntity.distQty != prevDistToDC
    }
    //Changed for IM 20728170
    if (processed) {
      log.info("inside docalcforSingleDc method -- processed  " + processed)
      if (!isSACalc) clearNegativeRemStockFromOrders(lstOrders, ordAllStMap, lstStores, moq, moqFlag)
      //    if(cbDistEntity.distQty > cbDistEntity.remQty) {
      //      cbDistEntity.distQty = getPossibleDist(prevDistToDC + cbDistEntity.remQty)
      //    } 
      // Fixed stores should be excluded from distribution
       var lstFixStores = (if(!isAutoExpAllowed && !isNegativeDistAutoExp)lstStores.filter(p => p.fixedStore == true) else  List[CalcStoreEntity]())
       if(isArticleExchange) lstFixStores= List[CalcStoreEntity]()
      var lstSpt = lstStores.diff(lstFixStores) //.sortWith((a, b) => (a.split1+a.split2+a.split3+a.split4) > (b.split1+b.split1+b.split1+b.split1))
      //Sum of store wish 
      val sumSpt = isSACalc match { case true => lstSpt.foldLeft(0f)((a, b) => { a + b.wish }); case false => lstSpt.foldLeft(0f)((a, b) => { a + (b.split1 + b.split2 + b.split3 + b.split4) }) }

      //Map to hold the % of share of each store based on the wish qty
      var stSpt1FMap = new HashMap[Int, Float]()
      val isPushAll = if (sumSpt == 0 && !isNegativeDistAutoExp) true else false
      var lstSpt1 = if (sumSpt == 0) {
        if(isKey){
          val lst = lstSpt.filter(_.shareValue>0)
          lst.foreach { a =>stSpt1FMap += a.storeId -> a.shareValue}
          lst
          }
        else if(isNegativeDistAutoExp){
          val ordSts = lstSpt.filter(st => (st.wish > 0 ||st.dist > 0|| st.akt_menge > 0))
          val sumDist = ordSts.foldLeft(0f)(_ + _.akt_menge)
          ordSts.foreach { a =>stSpt1FMap += a.storeId -> (a.akt_menge) * 100 / (sumDist)}
          ordSts
          } else lstSpt
      } else {
        val ordSts =  if(isNegativeDistAutoExp) lstSpt.filter(st => (st.akt_menge > 0 || (st.wish > 0 && st.akt_menge > 0))).sortWith((a, b) => a.wish > b.wish) 
        else if(isKey)lstSpt.filter(st => st.wish > 0 || st.shareValue>0).sortBy { -_.shareValue } 
        else if(!isFromAutoExport &&isFromBBD) lstSpt.filter(st => st.artDistPerct>0).sortBy { -_.artDistPerct }
        else lstSpt.filter(st => st.wish > 0).sortWith((a, b) => a.wish > b.wish)
        val sumSpt1 = ordSts.foldLeft(0f)(_ + _.wish)
        val sumDist = ordSts.foldLeft(0f)(_ + _.dist)
        ordSts.foreach(a => {
          //QC17872 Distribution is not proper after the store import if we make any distribution         
          //        stSpt1FMap += a.storeId -> (a.wish - a.dist) * 100 / (sumSpt1 - sumDist)
          if(iskey) stSpt1FMap += a.storeId -> a.shareValue
          else if(isNegativeDistAutoExp) stSpt1FMap += a.storeId -> (a.akt_menge) * 100 / (sumSpt1)
          else stSpt1FMap += a.storeId -> (a.wish) * 100 / (sumSpt1)
        })
        ordSts
      }
      //Check for duplicate store wish if so random distribution will be done for the left over stock 
      val containsDuplicates = lstSpt1.groupBy(a => a.dist1 + a.dist2 + a.dist3 + a.dist4).filter(_._2.size > 1).size > 0
      val lstSpt1Count = lstSpt1.size
      
      //Get possible distribution based on MOQ and factor
      
      cbDistEntity.distQty = if(!isBoxArtCal ==true && cbDistEntity.moq >= 1) getPossibleDist(cbDistEntity.remQty, cbDistEntity.distQty, moq, moqFlag) else cbDistEntity.distQty
      //The distribution will be removed if any of the orders are un-checked stock details panel.
      if (!isSACalc) clearDistForRemovedOrders(lstOrders, ordAllStMap, lstStores)
      //compute the previous distribution for DC

      //arrive new distribution
      val newDist = if (isSACalc) cbDistEntity.distQty else cbDistEntity.distQty - prevDistToDC
      //val newDist = cbDistEntity.distQty - prevDistToDC
      var newDistToDC = if (newDist >= 0) { // && cbDistEntity.wishQty != 0
        newDist
      } else {
        //pull QTY remove previous distribution and make a fresh distribution
        lstOrders = clearDistForNonFixedStores(lstOrders, ordAllStMap, lstFixStores, isSACalc,isNegativeDistAutoExp)
        //Clear Distribution from all non fixed stores
        clearStoreDist(lstSpt, isAutoExpAllowed,isNegativeDistAutoExp)
        val fixedDistribution = lstFixStores.foldLeft(0f)(_ + _.dist)
        val actDistribution = cbDistEntity.distQty - fixedDistribution
        cbDistEntity.distQty = if (actDistribution >= 0) actDistribution else 0f
        cbDistEntity.distQty
      }
      newDistToDC = if(!isBoxArtCal ==true && cbDistEntity.moq >= 1) getPossibleDist(cbDistEntity.remQty, newDistToDC, moq, moqFlag) else newDistToDC
  
    //Check for one MOQ distribution is required or not
      var oneMoqRequired = lstSpt1.filter(_.dist1 == 0).size > 0
      val tmpNewDistDC = newDistToDC
      if (lstOrders.size > 0) lstOrders = calcRemStock(lstOrders,cbDistEntity.moq,cbDistEntity.moqFlag,isZeroMoq = isZeroMoq)
      //    cbDistEntity.remQty = lstOrders.foldLeft(0f)(_+_.remStock)
      if (cbDistEntity.wishQty == cbDistEntity.distQty && prevDistToDC == 0) {
        //if wish and distribution is equal and previous distribution zero then make complete 
        // factor distribution
        isAllFactorDist = true
        
      }
      val actualDist = lstSpt1.foldLeft(0f)(_+_.akt_menge)
      if(isFromBBD){
       val lstGREOrders = lstOrders.filter(_.physicalStock >0).sortBy(_.deliveryDate)
       lstOrders = lstGREOrders ::: (lstOrders.groupBy(_.orderNo).filter(ele => !lstGREOrders.groupBy(_.orderNo).contains(ele._1)).flatMap(_._2).toList.sortBy(_.deliveryDate))
      }else lstOrders = lstOrders.sortBy(_.deliveryDate)
      breakable {
        for (ord <- lstOrders) {
          log.info("*****************************************" + ord.orderNo + "physical qty" + ord.physicalStock)
          if (newDistToDC <= 0 || lstSpt1.size <= 0) break
          //main method for distribution of order
          val order = distOrder(ord,isBoxArtCal)
          //        lstOrders.remove(_.orderNo == ord.orderNo)
          //        lstOrders.+:(order)
        }
      }
      
/* here getMoqQty1 used for decimal calc and moq flag false cases as for moq falg false case also we should use moq for kg piece*/           
def getMoqQty(moq: Float, moqFlag: Boolean): Float = if (moqFlag) moq else if(isBoxArtCal) moq else if(isZeroMoq) 0.01f else 1f

def getMoqQty1(moq: Float, moqFlag: Boolean): Float = if (moqFlag) moq else if(isBoxArtCal) moq else if(isZeroMoq) 0.01f else 1f

      /*
*This method is main control method to make distribution from order.
*This will call other methods like factor doFactorDist, doOneMoqDist
*and doRandomDist       
 */
      def distOrder(ordToDist: CalcOrderEntity, isBoxArtCal:Boolean = false): CalcOrderEntity = {
        var ord = ordToDist
          log.info("Sabitha"+ordToDist.remStock)
          if (ordToDist.remStock > 0) {
          log.info("inside distOrder method" + ordToDist.orderNo)
          //var ordRef = ordAllStMap.get(ord.orderNo)
          val previousDist = newDistToDC
          val maxQtyConsideredFromOrder= (ord.maxAllowedQty.isDefined  && (ord.remStock - ord.maxAllowedQty.get >= 0))  match { case true => ord.maxAllowedQty.get ; case false=>  ord.remStock}
          var fQty = if (maxQtyConsideredFromOrder - newDistToDC >= 0) newDistToDC else maxQtyConsideredFromOrder
          fQty = if(!isBoxArtCal && moq >=1) getPossibleDist(fQty, fQty, moq, moqFlag) else fQty
          var fStk = fQty
          oneMoqRequired= false
          if (cbDistEntity.moqFlag) fStk = getOneDicimal(fQty / moq)

          if (isAllFactorDist) {
            //do complete factor distribution in order to get the wish and distribution same.
              ord = doFactorDist(ord, fStk)
            //          newDistToDC = newDistToDC - fStk * moq
          } else {
            // QC19602 Min of one MOQ should be given to ordered stores
            if (oneMoqRequired) ord = doOneMoqDist(ord, fStk)
            remQtyZeroMoq = remQtyZeroMoq + previousDist
            
            fStk = getTwoDicimal1(fStk - ((previousDist - newDistToDC) / getMoqQty1(moq, moqFlag)))
            if (fStk > 0) {
              //compute the remainder
              // val remainder = getOneDicimal(fStk % lstSpt1.size)
              //if (remainder == 0 || fStk != remainder) {
              //do factor distribution by excluding remainder
              //fStk = fStk - remainder
              if(isKey && isSACalc) {
                 val ls = lstSpt1.filter { _.shareValue>0 }
                  /* here getMoqQty used for decimal calc and moq flag false cases as for moq falg false case also we should use moq for kg piece*/            
                 if(fStk<=(ls.size * moq)/ getMoqQty(moq, moqFlag)) ord = doOneMoqDist(ord, fStk) 
                   else { ord = doOneMoqDist(ord, (ls.size * moq)/ getMoqQty(moq, moqFlag))  ; ord = doFactorDist(ord, newDistToDC/ getMoqQty(moq, moqFlag)) }
                 }
              else if (isKey && !isSACalc) {
                val ls = lstSpt1.filter { _.shareValue > 0 }
                if (fStk <= (ls.size * moq) / getMoqQty(moq, moqFlag)) ord = doOneMoqDist(ord, fStk)
                else {
                  if (!oneMoqRequired) ord = doOneMoqDist(ord, (ls.size * moq) / getMoqQty(moq, moqFlag))
                  fStk = (if (oneMoqRequired) fStk else fStk - (ls.size * moq) / getMoqQty(moq, moqFlag))
                  ord = doFactorDist(ord, fStk)
                }
              }
              else ord = doFactorDist(ord, fStk)
              //} else {
              // fStk = 0
              //}
              // do one MOQ distribution for remainder 
              //ord = doOneMoqDist(ord, remainder)
              //          newDistToDC = newDistToDC - (fStk + remainder) * moq
            }
          }
        }
        ord
      }

      /*
* This is helper method for updating the order store distribution map.    
 */

      def updateOrderStoreMap(ord: CalcOrderEntity, st: CalcStoreEntity, fStk: Float) = {
        //get order reference
        log.info("Sabitha---->"+fStk)
        var ordRef = ord.ordTyp match { case 0 => ordAllStMap.get(ord.orderNo); case 1 => ordAllStMap.get(ord.suppNr) }
        var lstStBase = List[CalcStoreBaseEntity]()
        var sbEntity = CalcStoreBaseEntity(st.storeId, fStk, 0, 0, 0)
        var store = st
        store.dist1 = getTwoDicimal1(store.dist1 + fStk)
        store.dist = store.dist1
        if (ordRef != None) {
          lstStBase = ordRef.get
          //filter for store order reference
          val lstFilter = lstStBase.filter(_.storeId == st.storeId)
          // if the reference found then update
          if (lstFilter.size > 0) {
            val sbE = lstFilter.head
            if(isPushAll){
            sbE.dist1 = getTwoDicimal1(sbE.dist1 + fStk)}
            else
            {
              sbE.dist1 = getTwoDicimal1(sbE.dist1 + fStk)
            }
            //          lstStBase.remove(_.storeId == st.storeId)
            //          lstStBase.+:(sbEntity)
           alreadyDistStores = alreadyDistStores.+:(store)
          } else {
            lstStBase = lstStBase.+:(sbEntity)
          alreadyDistStores =  alreadyDistStores.+:(store)
          }
        } else {
          //add new order reference
         alreadyDistStores= alreadyDistStores.+:(store)
          lstStBase = lstStBase.+:(sbEntity)
        }
        if(isPushAll){
          newDistToDC = getTwoDicimal1(newDistToDC - fStk)
          }else{
        newDistToDC = getTwoDicimal1(newDistToDC - fStk)}
        log.info("Sabitha---->"+newDistToDC)
        ord.assignedStock = getTwoDicimal1(ord.assignedStock + fStk)
       // log.debug("assinedddd"+ord.assignedStock)
        ord.remStock = getTwoDicimal1(ord.remStock - fStk)
      //  log.debug("remstockkk"+ord.remStock)
        ordAllStMap += ord.orderNo -> lstStBase
        //      lstStores.remove(_.storeId == st.storeId)
        //      lstStores.+:(store)
      }
      /*
* This method is used to perform the factor distribution.
*/
      def doFactorDist(ord: CalcOrderEntity, dQty: Float): CalcOrderEntity = {
        var distStk = dQty
        var zeroMoq = dQty
        log.info("inside doFactorDist method")
        if (moqFlag) distStk = getOneDicimal(distStk * moq)
        var actDist = distStk
        val stCount = lstSpt1.size
        val stList = lstSpt1
        var factTQty = 0f
        if (isPushAll){
          doMoqDistFOrZeroMoq(ord,distStk)
        }else{
        lstSpt1.foreach(st => {
          if (actDist > 0 && newDistToDC > 0) {
            //get the factor form factor map computed earlier and round the quantity
            var fStk: Float = 0f
            if (isPushAll)
              if(iskey){ 
                fStk = getTwoDicimal1(distStk * stSpt1FMap.get(st.storeId).getOrElse(0f) / 100)
                if(fStk > newDistToDC){fStk = newDistToDC}
                }
                else {
                  fStk = getTwoDicimal1(distStk / stCount)
                  if(fStk > newDistToDC) fStk = newDistToDC 
                  }              
              
            else{
              fStk = getTwoDicimal1(distStk * stSpt1FMap.get(st.storeId).getOrElse(0f) / 100)
              if(fStk > newDistToDC) fStk = newDistToDC
            
            /*
         * The store share may not match with MOQ so the below will adjust 
         * it to next MOQ in this case there is a chance that the remaining 
         * quantity may not be sufficient so call checkQty() to adjust the 
         * quantity according to the remaining stock.  
         */
            /* restrcited rounding for box calc as user enterted value should be distributed not moq rounded value */  
            fStk = if(!isBoxArtCal && moq>=1) getCeiled2MOQ(fStk, moq, moqFlag) else fStk
            fStk = checkQty(ord.remStock, fStk, moq, moqFlag)
            //          if(fStk == 0) actDist = 0f
            //Changed for IM 20728170
            //QC 18839 the store wish is not fulfilled if the store has already some previous distribution
            //while applying the % of share we should check if we are giving more than wish of store.
            val stTotalWish = stList.foldLeft(0f)(_ + _.wish)
            val stTotalAssQty = stList.foldLeft(0f)(_ + _.akt_menge)
            val stTotalDist = stList.foldLeft(0f)(_ + _.dist)
            log.debug("valueee"+ (fStk -(fStk + st.dist - st.wish))+ "----- "+fStk+"----- "+st.dist)
            if (isNegativeDistAutoExp){
            if( fStk + st.dist > st.akt_menge)
              {
              fStk = fStk - (fStk + st.dist - st.akt_menge)
              if(fStk >ord.remStock)  fStk = checkQty(ord.remStock, fStk, moq, moqFlag)
              }
            }else if (fStk + st.dist > st.wish && stTotalDist < stTotalWish ) fStk = getTwoDicimal1(fStk - (fStk + st.dist - st.wish))
            factTQty += fStk
         //   log.info("NUnee "+fStk)
            if (fStk > 0) {
              if(fStk < st.wish){
                fStk = 0.01f
              }
              updateOrderStoreMap(ord, st, fStk)
           //   log.info("NUne "+actDist)
              actDist = actDist - fStk
              
            }}
          }
        })
        //      !!!!!important while rounding there might be rounding difference
        //      so compute rounding difference and for the difference call one MOQ distribution
        val roundDiff = getTwoDicimal1(actDist)   // getMoqQty1(moq, moqFlag))
        
        log.info ("roundDiff" +roundDiff  +"actDist" + actDist + "factTQty" +factTQty)
        val already_distributed =lstSpt1.foldLeft(0f)(_ + _.dist)
        log.info("sabitha "+isNegativeDistAutoExp+ " "+lstSpt1Count +" "+factTQty+" "+already_distributed)
        if (roundDiff > 0 && !isNegativeDistAutoExp) {
          isDiffDistribution = true
          ((roundDiff - lstSpt1Count) >= 0 && factTQty > 0) match {
            case true => doFactorDist(ord, roundDiff)
            case false => doOneMoqDist(ord, roundDiff)
          }
        }
        else if(roundDiff > 0 && isNegativeDistAutoExp && actualDist > already_distributed) {
          isDiffDistribution = true
          ((roundDiff - lstSpt1Count) >= 0 && factTQty > 0) match {
            case true => doFactorDist(ord, roundDiff)
            case false => doOneMoqDist(ord, roundDiff)
          }
        }}
        ord
      }

      /*
 * This method is used to check whether one MOQ distribution is required or not
 * also checks the possibility whether one MOQ cab be given to all stores. If not 
 * possible then the the random distribution is called. This is a recursive function 
 *   
 */
      
      def doMoqDistFOrZeroMoq(ord: CalcOrderEntity,stk: Float)
      {
       var actDistt = stk
         lstSpt1.foreach(st => {
          if (actDistt > 0 && newDistToDC>0) {       
              updateOrderStoreMap(ord, st, 0.01f)
              log.info("count enters----->"+actDistt)
              // zeroMoq = zeroMoq - 0.01f
               actDistt = getTwoDicimal1(actDistt - 0.01f)
       
          
        }})
        log.info("act dist"+actDistt)
        log.info("new dist"+newDistToDC)
        if(actDistt > 0&& newDistToDC>0)
        {
          doMoqDistFOrZeroMoq(ord,actDistt)
        }
       
      }
      
      
      
      def doOneMoqDist(ord: CalcOrderEntity, distStk: Float): CalcOrderEntity = {
        // QC19602 Min of one MOQ should be given to ordered stores
        var order = ord
        log.info("inside doOneMoqDist method")
        var stk = distStk
        if (moqFlag) stk = getOneDicimal(stk * moq)
       // if (stk - newDistToDC > 0) stk = newDistToDC
        stk = checkQty(ord.remStock, stk, moq, moqFlag)
        var oneMoq4St = getTwoDicimal1(lstSpt1Count * moq)
        /* for autexport negative Case we conside stores with less dist than akt_menge */        
        val oneMoqSts = if(iskey){if(flag) {lstSpt1.filter(_.dist1 == 0).sortBy {- _.shareValue}.sortBy { x => x.BC } } else lstSpt1.filter(_.dist1 == 0).sortBy { -_.shareValue } } 
                              else if(flag)lstSpt1.filter(_.dist1 == 0).sortBy { x => x.BC }  else if(isNegativeDistAutoExp) lstSpt1.filter(ele =>(ele.dist1 < ele.akt_menge)) else lstSpt1.filter(_.dist1 == 0)
        val oneMoqStList = if (oneMoqSts.size > 0) oneMoqSts else { oneMoqRequired = false; lstSpt1 }
        //Changed for IM 20728170
        /* for autexport negative Case we conside stores with less dist than akt_menge */        
        val stsWithLessDist = isSACalc match { case true => lstSpt1.filter(st => st.dist1 < st.wish); case false => if(isNegativeDistAutoExp) lstSpt1.filter(ele =>(ele.dist1 < ele.akt_menge)) else lstSpt1.filter(st => st.dist1 < st.split1) }
        if (!moqFlag && !oneMoqRequired) {
          oneMoq4St = lstSpt1Count
        }
        //Changed for IM 20728170
        //        if (stk - oneMoq4St > 0 && (stsWithLessDist.size == 0 || lstSpt1.size == lstSpt1.filter(_.dist1 == 0).size)) {
        if (stk - oneMoq4St > 0 && lstSpt1.size == lstSpt1.filter(_.dist1 == 0).size) {
          stk = getOneDicimal(stk - oneMoq4St)
            if(oneMoqStList.filter { e=> e.split1>0 || e.wish>0 }.size>0  && !isNegativeDistAutoExp)
           oneMoqStList.filter { e=> e.split1>0 || e.wish>0 }.foreach(st => {
            updateOrderStoreMap(ord, st, moq)
          })
          else
            oneMoqStList.foreach(st => {
            updateOrderStoreMap(ord, st, moq)
          })
          
        } else {
          //list.distinct.size != list.size
          stk = checkQty(order.remStock, stk, moq, moqFlag)
//          if(stk<0.01)
//          {
//            if(stk >0.0090) stk =0.01f else stk = 0.00f
//          }
          /*here for decimal box calculation for moq flag false case we take moq not 1f from getmoqqty ..phanee */
          log.info("iPhone-->"+(stk >0 && stk<getMoqQty(moq, moqFlag) && isZeroMoq))
          if(stk >0 && stk<getMoqQty(moq, moqFlag) && isZeroMoq)
          {
              val rndOrd = doRandomDist(ord, stk)
              if(rndOrd.maxAllowedQty.isDefined && rndOrd.maxAllowedQty.get - rndOrd.assignedStock >=0 && !isKey) stk = rndOrd.maxAllowedQty.get - rndOrd.assignedStock
              else if(rndOrd.maxAllowedQty.isDefined) stk = 0
              else if(isKey && !isSACalc) stk=0
            
          }else if (stk > 0 && (stk >= getMoqQty(moq, moqFlag) || (isBoxArtCal && stk < moq)) ) {
            if (containsDuplicates && stsWithLessDist.size == 0 && !isNegativeDistAutoExp && (!isZeroMoq )) {
              val rndOrd = doRandomDist(ord, stk)
              if(rndOrd.maxAllowedQty.isDefined && rndOrd.maxAllowedQty.get - rndOrd.assignedStock >=0 && !isKey) stk = rndOrd.maxAllowedQty.get - rndOrd.assignedStock
              else if(rndOrd.maxAllowedQty.isDefined) stk = 0
              else if(isKey && !isSACalc) stk=0
            } else {
              //Changed for IM 20728170
              val lstDistSts = {
                if ((sumSpt > 0 || isNegativeDistAutoExp) && stsWithLessDist.size > 0) stsWithLessDist
                else if (oneMoqSts.size > 0) oneMoqSts else {if(iskey){if(lstSpt1.filter(_.shareValue>0).size>0)lstSpt1.filter(_.shareValue>0) else{stk=0;List()} } else if(isNegativeDistAutoExp) {if(lstSpt1.filter(ele =>(ele.dist1 < ele.akt_menge)).size>0)lstSpt1.filter(ele =>(ele.dist1 < ele.akt_menge)) else{stk=0;List()} }else lstSpt1}
              }
              lstDistSts.sortWith((a, b) => a.wish > b.wish).foreach(st => { 
                if (stk > 0) {
                  /* box art calculation for (decimal moq ,moq flag false, box display true) ..last distribution should be given to already distributed stores ..Phanee*/
                  if(isBoxArtCal && (!isZeroMoq)){
                    if(alreadyDistStores.size >0)
                      {
                    val alreadyDistStr =   if(stsWithLessDist.size ==0) alreadyDistStores.sortWith((a, b) => (a.wish-a.dist1) > (b.wish-b.dist1)).head else st
                    updateOrderStoreMap(ord, alreadyDistStr, stk)
                    stk = getOneDicimal(stk - stk)
                      }
                  } else if(isDecimal && moqFlag == true &&(!isZeroMoq)){
                   /* box art calculation for (decimal moq ,moq flag true, box display true) ..last distribution should be given to already distributed stores ..Phanee*/
                    if(alreadyDistStores.size >0)
                   {
                     val alreadyDistStr =   if(stsWithLessDist.size ==0) alreadyDistStores.sortWith((a, b) => (a.wish-a.dist1) > (b.wish-b.dist1)).head else st
                    updateOrderStoreMap(ord, alreadyDistStr, moq)
                    stk = getOneDicimal(stk - moq)
                    } 
                   else {
                     updateOrderStoreMap(ord, st, moq)
                    stk = getOneDicimal(stk - moq)
                   } 
                  
                  
                  }else{
                  /* ufm 995 - selected art gap exchanging with target article half gap half distributed */
                    if(stk == moq && moqFlag == true){
                       updateOrderStoreMap(ord, st, moq)
                    stk = getOneDicimal(stk - moq)
                     }else if(stk>moq && moqFlag == true ){
                    /* when user enters qty is less than of wish stores count * moq (previously 1f is distributing now we are adjusting to distribute 1 moq is stk is > moq and moq true*/
                     updateOrderStoreMap(ord, st, moq)
                    stk = getOneDicimal(stk - moq)
                     }
                    else{
                     updateOrderStoreMap(ord, st, 0.01.toFloat)
                    stk = getTwoDicimal1(stk - 0.01.toFloat)
                     }
                  }
                  
               
                }
              })
            }
          }
        }
        /* access amount should not be distributed after already_distributed the assty qty */
         val artWish = lstSpt1.foldLeft(0f)(_ + _.wish)
         val already_distributed =lstSpt1.foldLeft(0f)(_ + _.dist)
         var count =lstSpt1.filter(_.dist1 == 0).size 
        if(isNegativeDistAutoExp){
        
        if ((lstSpt1.filter(_.dist1 == 0).size > 0 || isDiffDistribution) && stk > 0 && actualDist > already_distributed) doOneMoqDist(ord, stk)
        }
        else if ((lstSpt1.filter(_.dist1 == 0).size > 0 || isDiffDistribution) && stk > 0 && artWish > already_distributed) {
          doOneMoqDist(ord, stk)
          }else if((lstSpt1.filter(_.dist1 == 0).size > 0 || isDiffDistribution) && stk > 0 && AssignedQty > already_distributed && already_distributed < remQtyZeroMoq){
            log.debug("already distributed...."+already_distributed+ AssignedQty +" "+remQtyZeroMoq)
            doOneMoqDist(ord, stk)
          }
        if((lstSpt1.filter(st => st.dist1 < st.wish).size>0) && iskey && isSACalc && stk>0) doOneMoqDist(ord, stk)
        
       ord
      }
      
      /*
* This method is used for random distribution. The util.Random.Shuffle take is used to 
 * arrive the number of store objects should be part of random distribution.
*/
      def doRandomDist(ord: CalcOrderEntity, distStk: Float): CalcOrderEntity = {
        var order = ord
        var dQty = checkQty(ord.remStock, distStk, moq, moqFlag)
        var rndSt = if (moqFlag) getOneDicimal(dQty / moq).toInt else dQty.toInt
        if(isBoxArtCal){
          if(rndSt ==0)  rndSt=1
        }
        var nonDistSts = {
          val zeroSts = {
            //QC17872 Distribution is not proper after the store import if we make any distribution
            if (sumSpt == 0){ if(iskey)  lstSpt1.filter(_.shareValue>0) else lstSpt1.filter(_.dist == 0) } else lstSpt1.filter(st => st.wish - st.dist > 0)
          }
          if (zeroSts.size > 0) zeroSts else lstSpt1
        }
//        var lstRandom = nonDistSts intersect (util.Random.(nonDistSts) take rndSt)
      var lstRandom =   if(iskey){ if(flag) { (nonDistSts intersect (nonDistSts.filter(_.shareValue>0).sortBy (- _.shareValue).sortBy { x => x.BC } take rndSt) ) } 
      else (nonDistSts intersect (nonDistSts.filter(_.shareValue>0).sortBy (- _.shareValue)  take rndSt) )}
      else if(flag){nonDistSts intersect (nonDistSts.sortBy { x => x.BC } take rndSt)}
      else (nonDistSts intersect (util.Random.shuffle(nonDistSts) take rndSt))
      if (lstRandom.size == 0 && iskey)  lstRandom = nonDistSts intersect (util.Random.shuffle(nonDistSts) take rndSt)
      
      if (lstRandom.size > 0) {
          breakable {
            for (rSt <- lstRandom) {
              if (dQty == 0) break
              if ((rSt.dist1 == 0 || moqFlag) && dQty >= moq) {
                dQty = getOneDicimal(dQty - moq)
                updateOrderStoreMap(ord, rSt, moq)
              } else {
                if (dQty > 0) {
                    /* box art calculation for (decimal moq ,moq flag false, box display true) ..last distribution should be given to already distributed stores ..Phanee*/
                  if(isBoxArtCal){
                   if(alreadyDistStores.size >0)
                      {
                      val alreadyDistStr = alreadyDistStores.head
                    updateOrderStoreMap(ord, alreadyDistStr, dQty)
                    dQty = getOneDicimal(dQty - dQty)
                      }
                  } else if(isDecimal && moqFlag == true){
                  /* box art calculation for (decimal moq ,moq flag true, box display true) ..last distribution should be given to already distributed stores ..Phanee*/
                 if(alreadyDistStores.size >0)
                   {
                    val alreadyDistStr = alreadyDistStores.sortWith((a, b) => (a.wish-a.dist1) > (b.wish-b.dist1)).head
                    updateOrderStoreMap(ord, alreadyDistStr, moq)
                    dQty = getOneDicimal(dQty - moq)
                    } 
                   else {
                     updateOrderStoreMap(ord, rSt, moq)
                    dQty = getOneDicimal(dQty - moq)
                   }
                  }
                  else{
                     updateOrderStoreMap(ord, rSt, 1f)
                    dQty = getOneDicimal(dQty - 1f)
                  }
                }
              }
            }
          }
          if(iskey && isSACalc) dQty=0
          if (dQty > 0 ) order = doRandomDist(order, dQty)
        }
      if(distStk >0 && isZeroMoq && distStk<getMoqQty(moq, moqFlag))
      {
        if(alreadyDistStores.size >0)
                      {
                      val alreadyDistStr = alreadyDistStores.head
                      updateOrderStoreMap(ord, alreadyDistStr, dQty)
                      dQty = getTwoDicimal1(dQty - dQty)
                      }
      }
        order
      }
      // Finally update the distribution entity with updated values
      cbDistEntity.storeInfo = Option(lstStores)
      cbDistEntity.ordStMap = ordAllStMap
      cbDistEntity.ordInfo = Option(lstOrders)
      /**Only particular DC's  distribution*/
      cbDistEntity.distQty = if (isSACalc) lstStores.foldLeft(0f)(_ + _.dist) else getDistForDC(ordAllStMap,isZeroMoq,isPushAll)
      cbDistEntity.remQty = lstOrders.foldLeft(0f)(_ + _.remStock) //cbDistEntity.remQty - tmpNewDistDC
      cbDistEntity.isCalcRequired = false
    } else {
      cbDistEntity.distQty = if (isSACalc) lstStores.foldLeft(0f)(_ + _.dist) else getDistForDC(ordAllStMap)
    }
    cbDistEntity
  }

  /**Clear the existing distribution*/
  private def clearSADistribution(calcEnty: CalcBaseEntity) = {
    
    var fixedStQty = 0f
    calcEnty.distEntity.foreach(dc => {
      val key = calcEnty.ordTyp match {
        case 1 => calcEnty.suppNr
        case _ => calcEnty.orderNo
      }
      val ordMap = dc.ordStMap.get(key)
      ordMap match {
        case Some(x) => {
          /**Fixed stores distribution still remains*/
          val fixedSts = dc.storeInfo.getOrElse(List()).filter(_.fixedStore)
          ordMap.get.foreach(stBe => {
            if (fixedSts.size > 0) {
              val isFixedSt = fixedSts.filter(_.storeId == stBe.storeId).size > 0
              if (!isFixedSt) stBe.dist1 = 0
              else fixedStQty += stBe.dist1
            } else stBe.dist1 = 0
          })
        }
        case _ => println("No order" + key + " found in order store map")
      }
      dc.distQty = 0
      /**Assigned quantity is less than the fixed quantity, then there is no  need to calculation*/
      if (fixedStQty > 0 && fixedStQty > calcEnty.distQty) calcEnty.distQty = 0f else calcEnty.distQty = calcEnty.distQty - fixedStQty
    })
  }

  /**
   * This method is used to compute the distribution done to Article
   * with order store reference map.
   */
  private def getPrevDistForArt(calcInputEnty: CalcBaseEntity): Float = {
    var preDist = 0f
    calcInputEnty.distEntity.foldLeft(preDist)((a, b) => a + getDistForDC(b.ordStMap))
  }

  /**Balance the Dc wish with distribution quantity*/
  private def balaceDcWishsQty(cbEntity: CalcBaseEntity) = {
    var cbInputEnty = cbEntity
    var dcWishQtyMap = collection.mutable.HashMap[Int, CalcDcBaseEntity]()
    /**Find the total dc wish*/
    val wishQty = cbEntity.distEntity.filter(a => a.wishQty > 0 && a.remQty > 0).foldLeft(0f)(_ + _.wishQty)
    /**calculate the total remaining quantity value*/
    var diffQty = 0f
     
    cbEntity.distEntity.sortBy(_.remQty).foreach(dc => {
      var dcF = dc.wishQty * 100 / wishQty
      var dcS = (dcF * cbEntity.distQty) / 100
      val fDist = getCeiled2MOQ(dcS, dc.moq, dc.moqFlag)
      diffQty += (dcS - fDist)
      dcWishQtyMap.+=(dc.dcNr -> CalcDcBaseEntity(dc.wishQty, fDist, getDistForDC(dc.ordStMap) + fDist))
    }) 
    diffQty = getOneDicimal(diffQty)
    if (diffQty > 0) {
      /**wish need to fully fill Dc's*/
      val wishNeedDcs = dcWishQtyMap.filter(ele => ele._2.wish > ele._2.balDist)
      if (wishNeedDcs.size > 0) {
        /**Fist priority is more wish DC*/
        wishNeedDcs.toSeq.sortWith((a, b) => a._2.wish > b._2.wish).foreach(wishDc => {
          val wishDcEnty = dcWishQtyMap.get(wishDc._1).get
          dcWishQtyMap.-=(wishDc._1)
          val wishDiff = wishDc._2.wish - wishDc._2.balDist
          if (diffQty >= wishDiff) {
            diffQty -= wishDiff
            addEleInDcWishQtyMap(dcWishQtyMap, wishDc._1, wishDc._2, wishDiff)
          } else {
            addEleInDcWishQtyMap(dcWishQtyMap, wishDc._1, wishDc._2, diffQty)
            diffQty = 0f
          }
        })
      } else {
        val maxDcNr = cbEntity.distEntity.maxBy(_.wishQty).dcNr
        val wishDcEnty = dcWishQtyMap.get(maxDcNr)
        dcWishQtyMap.-=(maxDcNr)
        wishDcEnty match {
          case Some(x) => addEleInDcWishQtyMap(dcWishQtyMap, maxDcNr, wishDcEnty.get, diffQty)
          case _ =>
          /**Nothing to do*/
        }
      }
    }
    /**Assign the calculated values to the calc Entity*/
    dcWishQtyMap.foreach(mapEle => cbInputEnty.distEntity.filter(_.dcNr == mapEle._1).foreach(ele => ele.distQty_=(mapEle._2.dist)))
  }

  /**Add element to the Hash map*/
  private def addEleInDcWishQtyMap(dcWishQtyMap: collection.mutable.HashMap[Int, CalcDcBaseEntity], dcNr: Int, enty: CalcDcBaseEntity, wishDiff: Float) = dcWishQtyMap.+=(dcNr -> CalcDcBaseEntity(enty.wish, enty.dist + wishDiff, enty.balDist))

  /*
* This method is used to perform calculation for a given DC
* Here the CalcBaseEntity should contain only one DC.
* This will internally call's doCalcForSingleDC(CalcDistributionEntity)
*  method.  
 */
  def doCalcForDC(calcInputEntity: CalcBaseEntity, isAutoExpAllowed: Boolean = false,tourlist:ListBuffer[Boolean]=null,tourmap:Map[Int,(Int,Int,Int,Int)]=null,isFromBBD:Boolean = false,isFromAutoExport:Boolean =false, isBoxArtCal :Boolean = false,isArtExchange:Boolean =false,isZeroMoq:Boolean=false): CalcBaseEntity = {
    var cbEntity = calcInputEntity
    var cbDistEntity = calcInputEntity.distEntity.head
    if (cbEntity.isSACalc) clearSADistribution(cbEntity)
    var ordStMap = cbDistEntity.ordStMap
    val prevDist = getDistForDC(ordStMap,isZeroMoq=isZeroMoq)
    if (cbDistEntity.distQty >= 0) {
      //    cbEntity.distQty = cbEntity.distQty - prevDist
      //    cbEntity.remQty = cbEntity.remQty + prevDist  
      //    cbEntity.distQty = cbEntity.distQty - cbDistEntity.distQty
      //    cbEntity.remQty = cbEntity.remQty - cbDistEntity.remQty
      /**First clear the previous distribution and assign new one*/
      if (cbEntity.isSACalc) cbDistEntity.distQty_=(cbEntity.distQty)
      cbDistEntity = if(tourlist!=null&& tourlist(0)) doCalcForSingleDCSplit(cbDistEntity, cbEntity.isSACalc,isKey=cbEntity.isKeyDist, isAutoExpAllowed = isAutoExpAllowed,tourlist=tourlist,tourmap=tourmap)
      else if(!isZeroMoq)doCalcForSingleDC(cbDistEntity, cbEntity.isSACalc,isKey=cbEntity.isKeyDist, isAutoExpAllowed = isAutoExpAllowed,isFromBBD=isFromBBD,isFromAutoExport=isFromAutoExport,isBoxArtCal= isBoxArtCal,isArticleExchange=isArtExchange)
          else doCalcForSingleDcZeroMoq(cbDistEntity, cbEntity.isSACalc,isKey=cbEntity.isKeyDist, isAutoExpAllowed = isAutoExpAllowed,isFromBBD=isFromBBD,isFromAutoExport=isFromAutoExport,isBoxArtCal= isBoxArtCal,isArticleExchange=isArtExchange,isZeroMoq=isZeroMoq)
      cbEntity.distEntity = List(cbDistEntity)
      //    cbEntity.distQty = cbEntity.distQty + cbDistEntity.distQty
      //    cbEntity.remQty = cbEntity.remQty - cbDistEntity.distQty
      //    cbEntity.distQty = cbEntity.distEntity.foldLeft(0f)(_+_.distQty)
      //    cbEntity.remQty = cbEntity.distEntity.foldLeft(0f)(_+_.remQty)
    } else {
      cbDistEntity.distQty = prevDist
    }
    
    cbEntity
  }
  /*
* This method is used to compute the distribution done to DC
* with order store reference map.  
 */
  private def getDistForDC(oSMap: Map[Long, List[CalcStoreBaseEntity]],isZeroMoq:Boolean =false,isPushAll:Boolean = false): Float = {
    if(isZeroMoq){     
      getTwoDicimal1(oSMap.foldLeft(0f)((a, b) => a + b._2.foldLeft(0f)((c, d) => c + (d.dist1 + d.dist2 + d.dist3 + d.dist4))))}
      else{
    getOneDicimal(oSMap.foldLeft(0f)((a, b) => a + b._2.foldLeft(0f)((c, d) => c + (d.dist1 + d.dist2 + d.dist3 + d.dist4))))}
  }

  /*
* This method is used to do automatic calculation for the given CalcDistributionEntity.
*     
 */
  private def doCalcForSingleDC(calcDistEntity: CalcDistributionEntity, isSACalc: Boolean, flag: Boolean=false,isKey:Boolean=false, isAutoExpAllowed: Boolean = false,isNegativeDistAutoExp: Boolean = false,isFromBBD: Boolean =false,isFromAutoExport:Boolean= false,isBoxArtCal :Boolean = false,isArticleExchange:Boolean = false): CalcDistributionEntity = {
    var iskey=isKey
    var isAllFactorDist = false
    var cbDistEntity = calcDistEntity
    val moq = calcDistEntity.moq
    val moqFlag = calcDistEntity.moqFlag
    var isDecimal = false
    if(moq% 1 != 0){
            isDecimal=true
          }
          else{
            isDecimal=false
          }
    /* already distributed stores to be stored to distribute tto them only when dist qty is less than moq*/
    var alreadyDistStores = List[CalcStoreEntity]()
    log.info("inside docalcforSingleDc method")
    var lstStores = (isKey,flag) match {
      case (true,true)=> {var sl = calcDistEntity.storeInfo.getOrElse(List()).sortBy { x => -x.shareValue } ;sl.sortBy { x => x.BC } } 
      case (true,false)=> {calcDistEntity.storeInfo.getOrElse(List()).sortBy { x => -x.shareValue } }
      case (false,true)=> calcDistEntity.storeInfo.getOrElse(List()).sortBy { x => x.BC }
      case (false,false)=> calcDistEntity.storeInfo.getOrElse(List())
    }
   
    var lstOrders = calcDistEntity.ordInfo.getOrElse(List())
    var ordAllStMap = cbDistEntity.ordStMap
    var prevDistToDC = getDistForDC(ordAllStMap)
    var isDiffDistribution = false
    cbDistEntity.distQty = if(!isBoxArtCal ==true) getPossibleDist(cbDistEntity.remQty, cbDistEntity.distQty, moq, moqFlag) else cbDistEntity.distQty
    /*adjusting distribute quantity..when same group target is selected for the two different selected articles */
    if(!isFromAutoExport &&isFromBBD){
      cbDistEntity.storeInfo.getOrElse(List()).filter(_.dist1>0).foreach(ele=>{
        log.info("cbDistEntity.distQty--->" + cbDistEntity.distQty +" store with zero dist % already distributed qty"+ ele.dist1)
        cbDistEntity.distQty= cbDistEntity.distQty-ele.dist1
      })
    }
    
    val processed = isSACalc match {
      case true => cbDistEntity.distQty >= 0
      case false => cbDistEntity.distQty >= 0 && cbDistEntity.distQty != prevDistToDC
    }
    //Changed for IM 20728170
    if (processed) {
      log.info("inside docalcforSingleDc method -- processed  " + processed)
      if (!isSACalc) clearNegativeRemStockFromOrders(lstOrders, ordAllStMap, lstStores, moq, moqFlag)
      //    if(cbDistEntity.distQty > cbDistEntity.remQty) {
      //      cbDistEntity.distQty = getPossibleDist(prevDistToDC + cbDistEntity.remQty)
      //    } 
      // Fixed stores should be excluded from distribution
       var lstFixStores = (if(!isAutoExpAllowed && !isNegativeDistAutoExp)lstStores.filter(p => p.fixedStore == true) else  List[CalcStoreEntity]())
       if(isArticleExchange) lstFixStores= List[CalcStoreEntity]()
      var lstSpt = lstStores.diff(lstFixStores) //.sortWith((a, b) => (a.split1+a.split2+a.split3+a.split4) > (b.split1+b.split1+b.split1+b.split1))
      //Sum of store wish 
      val sumSpt = isSACalc match { case true => lstSpt.foldLeft(0f)((a, b) => { a + b.wish }); case false => lstSpt.foldLeft(0f)((a, b) => { a + (b.split1 + b.split2 + b.split3 + b.split4) }) }

      //Map to hold the % of share of each store based on the wish qty
      var stSpt1FMap = new HashMap[Int, Float]()
      val isPushAll = if (sumSpt == 0 && !isNegativeDistAutoExp) true else false
      var lstSpt1 = if (sumSpt == 0) {
        if(isKey){
          val lst = lstSpt.filter(_.shareValue>0)
          lst.foreach { a =>stSpt1FMap += a.storeId -> a.shareValue}
          lst
          }
        else if(isNegativeDistAutoExp){
          val ordSts = lstSpt.filter(st => (st.wish > 0 ||st.dist > 0|| st.akt_menge > 0))
          val sumDist = ordSts.foldLeft(0f)(_ + _.akt_menge)
          ordSts.foreach { a =>stSpt1FMap += a.storeId -> (a.akt_menge) * 100 / (sumDist)}
          ordSts
          } else lstSpt
      } else {
        val ordSts =  if(isNegativeDistAutoExp) lstSpt.filter(st => (st.akt_menge > 0 || (st.wish > 0 && st.akt_menge > 0))).sortWith((a, b) => a.wish > b.wish) 
        else if(isKey)lstSpt.filter(st => st.wish > 0 || st.shareValue>0).sortBy { -_.shareValue } 
        else if(!isFromAutoExport &&isFromBBD) lstSpt.filter(st => st.artDistPerct>0).sortBy { -_.artDistPerct }
        else lstSpt.filter(st => st.wish > 0).sortWith((a, b) => a.wish > b.wish)
        val sumSpt1 = ordSts.foldLeft(0f)(_ + _.wish)
        val sumDist = ordSts.foldLeft(0f)(_ + _.dist)
        ordSts.foreach(a => {
          //QC17872 Distribution is not proper after the store import if we make any distribution         
          //        stSpt1FMap += a.storeId -> (a.wish - a.dist) * 100 / (sumSpt1 - sumDist)
          if(iskey) stSpt1FMap += a.storeId -> a.shareValue
          else if(isNegativeDistAutoExp) stSpt1FMap += a.storeId -> (a.akt_menge) * 100 / (sumSpt1)
          else stSpt1FMap += a.storeId -> (a.wish) * 100 / (sumSpt1)
        })
        ordSts
      }
      //Check for duplicate store wish if so random distribution will be done for the left over stock 
      val containsDuplicates = lstSpt1.groupBy(a => a.dist1 + a.dist2 + a.dist3 + a.dist4).filter(_._2.size > 1).size > 0
      val lstSpt1Count = lstSpt1.size
      
      //Get possible distribution based on MOQ and factor
      cbDistEntity.distQty = if(!isBoxArtCal ==true) getPossibleDist(cbDistEntity.remQty, cbDistEntity.distQty, moq, moqFlag) else cbDistEntity.distQty
      //The distribution will be removed if any of the orders are un-checked stock details panel.
      if (!isSACalc) clearDistForRemovedOrders(lstOrders, ordAllStMap, lstStores)
      //compute the previous distribution for DC

      //arrive new distribution
      val newDist = if (isSACalc) cbDistEntity.distQty else cbDistEntity.distQty - prevDistToDC
      //val newDist = cbDistEntity.distQty - prevDistToDC
      var newDistToDC = if (newDist >= 0) { // && cbDistEntity.wishQty != 0
        newDist
      } else {
        //pull QTY remove previous distribution and make a fresh distribution
        lstOrders = clearDistForNonFixedStores(lstOrders, ordAllStMap, lstFixStores, isSACalc,isNegativeDistAutoExp)
        //Clear Distribution from all non fixed stores
        clearStoreDist(lstSpt, isAutoExpAllowed,isNegativeDistAutoExp)
        val fixedDistribution = lstFixStores.foldLeft(0f)(_ + _.dist)
        val actDistribution = cbDistEntity.distQty - fixedDistribution
        cbDistEntity.distQty = if (actDistribution >= 0) actDistribution else 0f
        cbDistEntity.distQty
      }
      newDistToDC = if(!isBoxArtCal ==true) getPossibleDist(cbDistEntity.remQty, newDistToDC, moq, moqFlag) else newDistToDC
  
	  //Check for one MOQ distribution is required or not
      var oneMoqRequired = lstSpt1.filter(_.dist1 == 0).size > 0
      val tmpNewDistDC = newDistToDC
      if (lstOrders.size > 0) lstOrders = calcRemStock(lstOrders,cbDistEntity.moq,cbDistEntity.moqFlag)
      //    cbDistEntity.remQty = lstOrders.foldLeft(0f)(_+_.remStock)
      if (cbDistEntity.wishQty == cbDistEntity.distQty && prevDistToDC == 0) {
        //if wish and distribution is equal and previous distribution zero then make complete 
        // factor distribution
        isAllFactorDist = true
        
      }
      val actualDist = lstSpt1.foldLeft(0f)(_+_.akt_menge)
      if(isFromBBD){
       val lstGREOrders = lstOrders.filter(_.physicalStock >0).sortBy(_.deliveryDate)
       lstOrders = lstGREOrders ::: (lstOrders.groupBy(_.orderNo).filter(ele => !lstGREOrders.groupBy(_.orderNo).contains(ele._1)).flatMap(_._2).toList.sortBy(_.deliveryDate))
      }else lstOrders = lstOrders.sortBy(_.deliveryDate)
      breakable {
        for (ord <- lstOrders) {
          log.info("*****************************************" + ord.orderNo + "physical qty" + ord.physicalStock)
          if (newDistToDC <= 0 || lstSpt1.size <= 0) break
          //main method for distribution of order
          val order = distOrder(ord,isBoxArtCal)
          //        lstOrders.remove(_.orderNo == ord.orderNo)
          //        lstOrders.+:(order)
        }
      }
      
/* here getMoqQty1 used for decimal calc and moq flag false cases as for moq falg false case also we should use moq for kg piece*/           
def getMoqQty(moq: Float, moqFlag: Boolean): Float = if (moqFlag) moq else if(isBoxArtCal) moq else  1f

def getMoqQty1(moq: Float, moqFlag: Boolean): Float = if (moqFlag) moq else 1f

      /*
*This method is main control method to make distribution from order.
*This will call other methods like factor doFactorDist, doOneMoqDist
*and doRandomDist       
 */
      def distOrder(ordToDist: CalcOrderEntity, isBoxArtCal:Boolean = false): CalcOrderEntity = {
        var ord = ordToDist
       
          if (ordToDist.remStock > 0) {
          log.info("inside distOrder method" + ordToDist.orderNo)
          //var ordRef = ordAllStMap.get(ord.orderNo)
          val previousDist = newDistToDC
          val maxQtyConsideredFromOrder= (ord.maxAllowedQty.isDefined  && (ord.remStock - ord.maxAllowedQty.get >= 0))  match { case true => ord.maxAllowedQty.get ; case false=>  ord.remStock}
          var fQty = if (maxQtyConsideredFromOrder - newDistToDC >= 0) newDistToDC else maxQtyConsideredFromOrder
          fQty = if(!isBoxArtCal) getPossibleDist(fQty, fQty, moq, moqFlag) else fQty
          var fStk = fQty
          if (cbDistEntity.moqFlag) fStk = getOneDicimal(fQty / moq)

          if (isAllFactorDist) {
            //do complete factor distribution in order to get the wish and distribution same.
              ord = doFactorDist(ord, fStk)
            //          newDistToDC = newDistToDC - fStk * moq
          } else {
            // QC19602 Min of one MOQ should be given to ordered stores
            if (oneMoqRequired) ord = doOneMoqDist(ord, fStk)
            fStk = getOneDicimal(fStk - ((previousDist - newDistToDC) / getMoqQty1(moq, moqFlag)))
            if (fStk > 0) {
              //compute the remainder
              // val remainder = getOneDicimal(fStk % lstSpt1.size)
              //if (remainder == 0 || fStk != remainder) {
              //do factor distribution by excluding remainder
              //fStk = fStk - remainder
              if(isKey && isSACalc) {
                 val ls = lstSpt1.filter { _.shareValue>0 }
                  /* here getMoqQty used for decimal calc and moq flag false cases as for moq falg false case also we should use moq for kg piece*/            
                 if(fStk<=(ls.size * moq)/ getMoqQty(moq, moqFlag)) ord = doOneMoqDist(ord, fStk) 
                   else { ord = doOneMoqDist(ord, (ls.size * moq)/ getMoqQty(moq, moqFlag))  ; ord = doFactorDist(ord, newDistToDC/ getMoqQty(moq, moqFlag)) }
                 }
              else if (isKey && !isSACalc) {
                val ls = lstSpt1.filter { _.shareValue > 0 }
                if (fStk <= (ls.size * moq) / getMoqQty(moq, moqFlag)) ord = doOneMoqDist(ord, fStk)
                else {
                  if (!oneMoqRequired) ord = doOneMoqDist(ord, (ls.size * moq) / getMoqQty(moq, moqFlag))
                  fStk = (if (oneMoqRequired) fStk else fStk - (ls.size * moq) / getMoqQty(moq, moqFlag))
                  ord = doFactorDist(ord, fStk)
                }
              }
              else ord = doFactorDist(ord, fStk)
              //} else {
              // fStk = 0
              //}
              // do one MOQ distribution for remainder 
              //ord = doOneMoqDist(ord, remainder)
              //          newDistToDC = newDistToDC - (fStk + remainder) * moq
            }
          }
        }
        ord
      }

      /*
* This is helper method for updating the order store distribution map.    
 */

      def updateOrderStoreMap(ord: CalcOrderEntity, st: CalcStoreEntity, fStk: Float) = {
        //get order reference
        var ordRef = ord.ordTyp match { case 0 => ordAllStMap.get(ord.orderNo); case 1 => ordAllStMap.get(ord.suppNr) }
        var lstStBase = List[CalcStoreBaseEntity]()
        var sbEntity = CalcStoreBaseEntity(st.storeId, fStk, 0, 0, 0)
        var store = st
        store.dist1 = getOneDicimal(store.dist1 + fStk)
        store.dist = store.dist1
        if (ordRef != None) {
          lstStBase = ordRef.get
          //filter for store order reference
          val lstFilter = lstStBase.filter(_.storeId == st.storeId)
          // if the reference found then update
          if (lstFilter.size > 0) {
            val sbE = lstFilter.head
            sbE.dist1 = getOneDicimal(sbE.dist1 + fStk)
            //          lstStBase.remove(_.storeId == st.storeId)
            //          lstStBase.+:(sbEntity)
           alreadyDistStores = alreadyDistStores.+:(store)
          } else {
            lstStBase = lstStBase.+:(sbEntity)
          alreadyDistStores =  alreadyDistStores.+:(store)
          }
        } else {
          //add new order reference
         alreadyDistStores= alreadyDistStores.+:(store)
          lstStBase = lstStBase.+:(sbEntity)
        }
        newDistToDC = getOneDicimal(newDistToDC - fStk)
        ord.assignedStock = getOneDicimal(ord.assignedStock + fStk)
        ord.remStock = getOneDicimal(ord.remStock - fStk)
        ordAllStMap += ord.orderNo -> lstStBase
        //      lstStores.remove(_.storeId == st.storeId)
        //      lstStores.+:(store)
      }
      /*
* This method is used to perform the factor distribution.
*/
      def doFactorDist(ord: CalcOrderEntity, dQty: Float): CalcOrderEntity = {
        var distStk = dQty
        log.info("inside doFactorDist method")
        if (moqFlag) distStk = getOneDicimal(distStk * moq)
        var actDist = distStk
        val stCount = lstSpt1.size
        val stList = lstSpt1
        var factTQty = 0f
        lstSpt1.foreach(st => {
          if (actDist > 0 && newDistToDC > 0) {
            //get the factor form factor map computed earlier and round the quantity
            var fStk: Float = 0f
            if (isPushAll)
              if(iskey) fStk = getOneDicimal(distStk * stSpt1FMap.get(st.storeId).getOrElse(0f) / 100)
                else fStk = getOneDicimal(distStk / stCount)
            else
              fStk = getOneDicimal(distStk * stSpt1FMap.get(st.storeId).getOrElse(0f) / 100)
            /*
         * The store share may not match with MOQ so the below will adjust 
         * it to next MOQ in this case there is a chance that the remaining 
         * quantity may not be sufficient so call checkQty() to adjust the 
         * quantity according to the remaining stock.  
         */
            /* restrcited rounding for box calc as user enterted value should be distributed not moq rounded value */  
            fStk = if(!isBoxArtCal) getCeiled2MOQ(fStk, moq, moqFlag) else fStk
            fStk = checkQty(ord.remStock, fStk, moq, moqFlag)
            //          if(fStk == 0) actDist = 0f
            //Changed for IM 20728170
            //QC 18839 the store wish is not fulfilled if the store has already some previous distribution
            //while applying the % of share we should check if we are giving more than wish of store.
            val stTotalWish = stList.foldLeft(0f)(_ + _.wish)
            val stTotalAssQty = stList.foldLeft(0f)(_ + _.akt_menge)
            val stTotalDist = stList.foldLeft(0f)(_ + _.dist)
            if (isNegativeDistAutoExp){
            if( fStk + st.dist > st.akt_menge)
              {
              fStk = fStk - (fStk + st.dist - st.akt_menge)
              if(fStk >ord.remStock)  fStk = checkQty(ord.remStock, fStk, moq, moqFlag)
              }
            }else if (fStk + st.dist > st.wish && stTotalDist < stTotalWish ) fStk = fStk - (fStk + st.dist - st.wish)
            factTQty += fStk
            if (fStk > 0) {
              updateOrderStoreMap(ord, st, fStk)
              actDist = actDist - fStk
            }
          }
        })
        //      !!!!!important while rounding there might be rounding difference
        //      so compute rounding difference and for the difference call one MOQ distribution
        val roundDiff = getOneDicimal(actDist / getMoqQty1(moq, moqFlag))
        
        log.info ("roundDiff" +roundDiff  +"actDist" + actDist + "factTQty" +factTQty)
        val already_distributed =lstSpt1.foldLeft(0f)(_ + _.dist)
        if (roundDiff > 0 && !isNegativeDistAutoExp) {
          isDiffDistribution = true
          ((roundDiff - lstSpt1Count) >= 0 && factTQty > 0) match {
            case true => doFactorDist(ord, roundDiff)
            case false => doOneMoqDist(ord, roundDiff)
          }
        }
        else if(roundDiff > 0 && isNegativeDistAutoExp && actualDist > already_distributed) {
          isDiffDistribution = true
          ((roundDiff - lstSpt1Count) >= 0 && factTQty > 0) match {
            case true => doFactorDist(ord, roundDiff)
            case false => doOneMoqDist(ord, roundDiff)
          }
        }
        ord
      }

      /*
 * This method is used to check whether one MOQ distribution is required or not
 * also checks the possibility whether one MOQ cab be given to all stores. If not 
 * possible then the the random distribution is called. This is a recursive function 
 *   
 */
      def doOneMoqDist(ord: CalcOrderEntity, distStk: Float): CalcOrderEntity = {
        // QC19602 Min of one MOQ should be given to ordered stores
        var order = ord
        log.info("inside doOneMoqDist method")
        var stk = distStk
        if (moqFlag) stk = getOneDicimal(stk * moq)
        if (stk - newDistToDC > 0) stk = newDistToDC
        stk = checkQty(ord.remStock, stk, moq, moqFlag)
        var oneMoq4St = getOneDicimal(lstSpt1Count * moq)
        /* for autexport negative Case we conside stores with less dist than akt_menge */        
        val oneMoqSts = if(iskey){if(flag) {lstSpt1.filter(_.dist1 == 0).sortBy {- _.shareValue}.sortBy { x => x.BC } } else lstSpt1.filter(_.dist1 == 0).sortBy { -_.shareValue } } 
                              else if(flag)lstSpt1.filter(_.dist1 == 0).sortBy { x => x.BC }  else if(isNegativeDistAutoExp) lstSpt1.filter(ele =>(ele.dist1 < ele.akt_menge)) else lstSpt1.filter(_.dist1 == 0)
        val oneMoqStList = if (oneMoqSts.size > 0) oneMoqSts else { oneMoqRequired = false; lstSpt1 }
        //Changed for IM 20728170
        /* for autexport negative Case we conside stores with less dist than akt_menge */        
        val stsWithLessDist = isSACalc match { case true => lstSpt1.filter(st => st.dist1 < st.wish); case false => if(isNegativeDistAutoExp) lstSpt1.filter(ele =>(ele.dist1 < ele.akt_menge)) else lstSpt1.filter(st => st.dist1 < st.split1) }
        if (!moqFlag && !oneMoqRequired) {
          oneMoq4St = lstSpt1Count
        }
        //Changed for IM 20728170
        //        if (stk - oneMoq4St > 0 && (stsWithLessDist.size == 0 || lstSpt1.size == lstSpt1.filter(_.dist1 == 0).size)) {
        if (stk - oneMoq4St > 0 && lstSpt1.size == lstSpt1.filter(_.dist1 == 0).size) {
          stk = getOneDicimal(stk - oneMoq4St)
            if(oneMoqStList.filter { e=> e.split1>0 || e.wish>0 }.size>0  && !isNegativeDistAutoExp)
           oneMoqStList.filter { e=> e.split1>0 || e.wish>0 }.foreach(st => {
            updateOrderStoreMap(ord, st, moq)
          })
          else
            oneMoqStList.foreach(st => {
            updateOrderStoreMap(ord, st, moq)
          })
          
        } else {
          //list.distinct.size != list.size
          stk = checkQty(order.remStock, stk, moq, moqFlag)
          /*here for decimal box calculation for moq flag false case we take moq not 1f from getmoqqty ..phanee */
          if (stk > 0 && (stk >= getMoqQty(moq, moqFlag) || (isBoxArtCal && stk < moq))) {
            if (containsDuplicates && stsWithLessDist.size == 0 && !isNegativeDistAutoExp) {
              val rndOrd = doRandomDist(ord, stk)
              if(rndOrd.maxAllowedQty.isDefined && rndOrd.maxAllowedQty.get - rndOrd.assignedStock >=0 && !isKey) stk = rndOrd.maxAllowedQty.get - rndOrd.assignedStock
              else if(rndOrd.maxAllowedQty.isDefined) stk = 0
              else if(isKey && !isSACalc) stk=0
            } else {
              //Changed for IM 20728170
              val lstDistSts = {
                if ((sumSpt > 0 || isNegativeDistAutoExp) && stsWithLessDist.size > 0) stsWithLessDist
                else if (oneMoqSts.size > 0) oneMoqSts else {if(iskey){if(lstSpt1.filter(_.shareValue>0).size>0)lstSpt1.filter(_.shareValue>0) else{stk=0;List()} } else if(isNegativeDistAutoExp) {if(lstSpt1.filter(ele =>(ele.dist1 < ele.akt_menge)).size>0)lstSpt1.filter(ele =>(ele.dist1 < ele.akt_menge)) else{stk=0;List()} }else lstSpt1}
              }
              lstDistSts.sortWith((a, b) => a.wish > b.wish).foreach(st => {
                if (stk > 0) {
                  /* box art calculation for (decimal moq ,moq flag false, box display true) ..last distribution should be given to already distributed stores ..Phanee*/
                  if(isBoxArtCal){
                    if(alreadyDistStores.size >0)
                      {
                    val alreadyDistStr =   if(stsWithLessDist.size ==0) alreadyDistStores.sortWith((a, b) => (a.wish-a.dist1) > (b.wish-b.dist1)).head else st
                    updateOrderStoreMap(ord, alreadyDistStr, stk)
                    stk = getOneDicimal(stk - stk)
                      }
                  } else if(isDecimal && moqFlag == true ){
                   /* box art calculation for (decimal moq ,moq flag true, box display true) ..last distribution should be given to already distributed stores ..Phanee*/
                    if(alreadyDistStores.size >0)
                   {
                     val alreadyDistStr =   if(stsWithLessDist.size ==0) alreadyDistStores.sortWith((a, b) => (a.wish-a.dist1) > (b.wish-b.dist1)).head else st
                    updateOrderStoreMap(ord, alreadyDistStr, moq)
                    stk = getOneDicimal(stk - moq)
                    } 
                   else {
                     updateOrderStoreMap(ord, st, moq)
                    stk = getOneDicimal(stk - moq)
                   } 
                  
                  
                  }else{
					        /* ufm 995 - selected art gap exchanging with target article half gap half distributed */
                    if(stk == moq && moqFlag == true){
                       updateOrderStoreMap(ord, st, moq)
                    stk = getOneDicimal(stk - moq)
                     }else if(stk>moq && moqFlag == true ){
                    /* when user enters qty is less than of wish stores count * moq (previously 1f is distributing now we are adjusting to distribute 1 moq is stk is > moq and moq true*/
                     updateOrderStoreMap(ord, st, moq)
                    stk = getOneDicimal(stk - moq)
                     }
                    else{
                     updateOrderStoreMap(ord, st, 1f)
                    stk = getOneDicimal(stk - 1f)
                     }
                  }
                  
               
                }
              })
            }
          }
        }
        /* access amount should not be distributed after already_distributed the assty qty */
         val artWish = lstSpt1.foldLeft(0f)(_ + _.wish)
         val already_distributed =lstSpt1.foldLeft(0f)(_ + _.dist)
        if(isNegativeDistAutoExp){
        
        if ((lstSpt1.filter(_.dist1 == 0).size > 0 || isDiffDistribution) && stk > 0 && actualDist > already_distributed) doOneMoqDist(ord, stk)
        }
        else if ((lstSpt1.filter(_.dist1 == 0).size > 0 || isDiffDistribution) && stk > 0 && artWish > already_distributed) {
          doOneMoqDist(ord, stk)
          }
        if((lstSpt1.filter(st => st.dist1 < st.wish).size>0) && iskey && isSACalc && stk>0) doOneMoqDist(ord, stk)
        
       ord
      }
      
      /*
* This method is used for random distribution. The util.Random.Shuffle take is used to 
 * arrive the number of store objects should be part of random distribution.
*/
      def doRandomDist(ord: CalcOrderEntity, distStk: Float): CalcOrderEntity = {
        var order = ord
        var dQty = checkQty(ord.remStock, distStk, moq, moqFlag)
        var rndSt = if (moqFlag) getOneDicimal(dQty / moq).toInt else dQty.toInt
        if(isBoxArtCal){
          if(rndSt ==0)  rndSt=1
        }
        var nonDistSts = {
          val zeroSts = {
            //QC17872 Distribution is not proper after the store import if we make any distribution
            if (sumSpt == 0){ if(iskey)  lstSpt1.filter(_.shareValue>0) else lstSpt1.filter(_.dist == 0) } else lstSpt1.filter(st => st.wish - st.dist > 0)
          }
          if (zeroSts.size > 0) zeroSts else lstSpt1
        }
//        var lstRandom = nonDistSts intersect (util.Random.(nonDistSts) take rndSt)
      var lstRandom =   if(iskey){ if(flag) { (nonDistSts intersect (nonDistSts.filter(_.shareValue>0).sortBy (- _.shareValue).sortBy { x => x.BC } take rndSt) ) } 
      else (nonDistSts intersect (nonDistSts.filter(_.shareValue>0).sortBy (- _.shareValue)  take rndSt) )}
      else if(flag){nonDistSts intersect (nonDistSts.sortBy { x => x.BC } take rndSt)}
      else (nonDistSts intersect (util.Random.shuffle(nonDistSts) take rndSt))
      if (lstRandom.size == 0 && iskey)  lstRandom = nonDistSts intersect (util.Random.shuffle(nonDistSts) take rndSt)
      
      if (lstRandom.size > 0) {
          breakable {
            for (rSt <- lstRandom) {
              if (dQty == 0) break
              if ((rSt.dist1 == 0 || moqFlag) && dQty >= moq) {
                dQty = getOneDicimal(dQty - moq)
                updateOrderStoreMap(ord, rSt, moq)
              } else {
                if (dQty > 0) {
                    /* box art calculation for (decimal moq ,moq flag false, box display true) ..last distribution should be given to already distributed stores ..Phanee*/
                  if(isBoxArtCal){
                   if(alreadyDistStores.size >0)
                      {
                      val alreadyDistStr = alreadyDistStores.head
                    updateOrderStoreMap(ord, alreadyDistStr, dQty)
                    dQty = getOneDicimal(dQty - dQty)
                      }
                  } else if(isDecimal && moqFlag == true){
                  /* box art calculation for (decimal moq ,moq flag true, box display true) ..last distribution should be given to already distributed stores ..Phanee*/
                 if(alreadyDistStores.size >0)
                   {
                    val alreadyDistStr = alreadyDistStores.sortWith((a, b) => (a.wish-a.dist1) > (b.wish-b.dist1)).head
                    updateOrderStoreMap(ord, alreadyDistStr, moq)
                    dQty = getOneDicimal(dQty - moq)
                    } 
                   else {
                     updateOrderStoreMap(ord, rSt, moq)
                    dQty = getOneDicimal(dQty - moq)
                   }
                  }
                  else{
                     updateOrderStoreMap(ord, rSt, 1f)
                    dQty = getOneDicimal(dQty - 1f)
                  }
                }
              }
            }
          }
          if(iskey && isSACalc) dQty=0
          if (dQty > 0 ) order = doRandomDist(order, dQty)
        }
        order
      }
      // Finally update the distribution entity with updated values
      cbDistEntity.storeInfo = Option(lstStores)
      cbDistEntity.ordStMap = ordAllStMap
      cbDistEntity.ordInfo = Option(lstOrders)
      /**Only particular DC's  distribution*/
      cbDistEntity.distQty = if (isSACalc) lstStores.foldLeft(0f)(_ + _.dist) else getDistForDC(ordAllStMap)
      cbDistEntity.remQty = lstOrders.foldLeft(0f)(_ + _.remStock) //cbDistEntity.remQty - tmpNewDistDC
      cbDistEntity.isCalcRequired = false
    } else {
      cbDistEntity.distQty = if (isSACalc) lstStores.foldLeft(0f)(_ + _.dist) else getDistForDC(ordAllStMap)
    }
    cbDistEntity
  }

  def adjustDistribution(lstSpt: List[CalcStoreEntity],tourStores: Map[Int, (Int, Int, Int, Int)],excludetours4push: (Boolean, Boolean, Boolean, Boolean)
          ,osmap:HashMap[Long, List[CalcStoreBaseEntity]], lstOrders: List[CalcOrderEntity]) = {
    var ordAllStMap = osmap
    var sum = 0f
    var allMap: Map[Int, Map[Int, Float]] = Map()
    var lst: List[CalcStoreEntity] = List()
    tourStores.foreach { f =>
      lstSpt.filter(_.storeId == (f._1)).foreach { st =>
        var exSptMap: Map[Int, Float] = Map()
        var sptMap: Map[Int, Float] = Map()
        if (!excludetours4push._1 && f._2._1 == 1 && st.split1 > 0 && st.dist1 > 0) sptMap = sptMap + (1 -> (st.dist1))
        if (!excludetours4push._2 && f._2._2 == 1 && st.split2 > 0 && st.dist2 > 0) sptMap = sptMap + (2 -> (st.dist2))
        if (!excludetours4push._3 && f._2._3 == 1 && st.split3 > 0 && st.dist3 > 0) sptMap = sptMap + (3 -> (st.dist3))
        if (!excludetours4push._4 && f._2._4 == 1 && st.split4 > 0 && st.dist4 > 0) sptMap = sptMap + (4 -> (st.dist4))
        var remStk = sptMap.foldLeft(0f)((a, b) => a + b._2)

        if (excludetours4push._1 && f._2._1 == 1 && st.split1 > 0 && st.split1 - st.dist1 > 0) exSptMap = exSptMap + (1 -> (st.split1 - st.dist1))
        if (excludetours4push._2 && f._2._2 == 1 && st.split2 > 0 && st.split2 - st.dist2 > 0) exSptMap = exSptMap + (2 -> (st.split2 - st.dist2))
        if (excludetours4push._3 && f._2._3 == 1 && st.split3 > 0 && st.split3 - st.dist3 > 0) exSptMap = exSptMap + (3 -> (st.split3 - st.dist3))
        if (excludetours4push._4 && f._2._4 == 1 && st.split4 > 0 && st.split4 - st.dist4 > 0) exSptMap = exSptMap + (4 -> (st.split4 - st.dist4))
        //        var sqty=exSptMap.foldLeft(0f)((a,b)=>a+b._2)
        //        allMap=allMap+(st.storeId->exSptMap)
        if (exSptMap.nonEmpty) lst = lst ++ List(st)
        sum += remStk

        breakable {

          ordAllStMap.foreach(oStM => {
            if (remStk == 0) break
            var ordFilter = lstOrders.filter(_.orderNo == oStM._1)
            var oDTSLst = oStM._2
            oDTSLst.foreach(odts => {
              if (odts.storeId == st.storeId) {
                if (ordFilter.size > 0) {
                  var order = ordFilter.head

                  for (a <- sptMap if (remStk > 0)) {
                    a._1 match {
                      case 1 => {
                        if (odts.dist1 > 0) {
                          //                  val rem:Float = st.dist1-st.split1
                          val temp = if (odts.dist1 <= remStk) odts.dist1 else remStk
                          remStk = remStk - temp
                          odts.dist1 = odts.dist1 - temp
                          st.dist1 = st.dist1 - temp; st.dist = st.dist - temp
                          order.assignedStock = order.assignedStock - temp
                          order.remStock = order.remStock + temp
                        }
                      }
                      case 2 => {
                        if (odts.dist2 > 0) {
                          //                  val rem:Float = st.dist2-st.split2
                          val temp = if (odts.dist2 <= remStk) odts.dist2 else remStk
                          odts.dist2 = odts.dist2 - temp
                          st.dist2 = st.dist2 - temp; st.dist = st.dist - temp
                          order.assignedStock = order.assignedStock - temp
                          order.remStock = order.remStock + temp
                          remStk = remStk - temp
                        }
                      }
                      case 3 => {
                        if (odts.dist3 > 0) {
                          val rem: Float = st.dist3 - st.split3
                          val temp = if (odts.dist3 <= remStk) odts.dist3 else remStk
                          odts.dist3 = odts.dist3 - temp
                          st.dist3 = st.dist3 - temp; st.dist = st.dist - temp
                          order.assignedStock = order.assignedStock - temp
                          order.remStock = order.remStock + temp
                          remStk = remStk - temp
                        }
                      }
                      case 4 => {
                        if (odts.dist4 > 0) {
                          //                  val rem:Float = st.dist4-st.split4
                          val temp = if (odts.dist4 <= remStk) odts.dist4 else remStk
                          odts.dist4 = odts.dist4 - temp
                          st.dist4 = st.dist4 - temp; st.dist = st.dist - temp
                          order.assignedStock = order.assignedStock - temp
                          order.remStock = order.remStock + temp
                          remStk = remStk - temp
                        }
                      }
                    }
                  }

                }

              }
            })
          })

        } //break

      }
    }

    (lst, sum)
  }
  def clearExcessdistAndReassign(lstSpt1:List[CalcStoreEntity],osmap:HashMap[Long, List[CalcStoreBaseEntity]]
      ,lstOrders: List[CalcOrderEntity],moq:Float,moqFlag:Boolean,tourlist:ListBuffer[Boolean]=null,tourmap:Map[Int,(Int,Int,Int,Int)]=null)={
        var ordAllStMap=osmap
        
        var excludetours4push:(Boolean,Boolean,Boolean,Boolean) = (false,false,false,false)
        val lst=ListBuffer[CalcStoreEntity]()
        var newDist=0f
        lstSpt1.foreach { st => 
        var sptMap:Map[Int,Float]=Map()
        var fSt=st
        var tSptQty=0f
        var count=0
        if(tourlist!=null && tourlist(0) && tourmap !=null && tourmap.get(st.storeId)!=None) {
        excludetours4push = (tourlist(1),tourlist(2),tourlist(3),tourlist(4))
        tourmap.get(st.storeId).map(f => {
          if(!excludetours4push._1 && f._1==1 && st.split1>0)count=count+1
          if(!excludetours4push._2 && f._2==1 && st.split2>0)count=count+1
          if(!excludetours4push._3 && f._3==1 && st.split3>0)count=count+1
          if(!excludetours4push._4 && f._4==1 && st.split4>0)count=count+1
//        count = Map(1 -> st.split1, 2 -> st.split2, 3 -> st.split3, 4 -> st.split4).filter(_._2 > 0).size
        if(excludetours4push._1 && f._1==1 && st.split1>0 && st.dist1-st.split1>0 ) sptMap=sptMap+(1->(st.dist1-st.split1))
        if(excludetours4push._2 && f._2==1 && st.split2>0 && st.dist2-st.split2>0 ) sptMap=sptMap+(2->(st.dist2-st.split2))
        if(excludetours4push._3 && f._3==1 && st.split3>0 && st.dist3-st.split3>0 ) sptMap=sptMap+(3->(st.dist3-st.split3))
        if(excludetours4push._4 && f._4==1 && st.split4>0 && st.dist4-st.split4>0 ) sptMap=sptMap+(4->(st.dist4-st.split4))
        tSptQty = sptMap.size
        })
       }
        
    var remStk = sptMap.foldLeft(0f)((a,b)=>a+b._2) 
    
    if(count==0&&tSptQty>0){lst.+=(st);newDist+=(sptMap.foldLeft(0f)((a,b)=>a+b._2))}
    
    breakable{
    ordAllStMap.foreach(oStM => {
      if(remStk==0)break
      var ordFilter = lstOrders.filter(_.orderNo == oStM._1)
      var oDTSLst = oStM._2
      oDTSLst.foreach(odts => {
        if (odts.storeId==st.storeId) {
          if (ordFilter.size > 0) {
            var order = ordFilter.head
            
            for(a<-sptMap if(remStk>0)){
              a._1 match{
                case 1 =>  {if(odts.dist1>0){
                  val rem:Float = st.dist1-st.split1
                  val temp =if (odts.dist1 <= rem) odts.dist1  else rem
                  odts.dist1=odts.dist1-temp
                  st.dist1 = st.dist1 - temp;st.dist = st.dist - temp
                  order.assignedStock = order.assignedStock - temp
                  order.remStock = order.remStock + temp
                  remStk=remStk-temp}
                }
                case 2 =>{if(odts.dist2>0){
                  val rem:Float = st.dist2-st.split2
                  val temp =if (odts.dist2 <= rem) odts.dist2  else rem
                  odts.dist2=odts.dist2-temp
                  st.dist2 = st.dist2 - temp;st.dist = st.dist - temp
                  order.assignedStock = order.assignedStock - temp
                  order.remStock = order.remStock + temp
                  remStk=remStk-temp}
                }
                case 3 =>{if(odts.dist3>0){
                  val rem:Float = st.dist3-st.split3
                  val temp =if (odts.dist3 <= rem) odts.dist3  else rem
                  odts.dist3=odts.dist3-temp
                  st.dist3 = st.dist3 - temp;st.dist = st.dist - temp
                  order.assignedStock = order.assignedStock - temp
                  order.remStock = order.remStock + temp
                  remStk=remStk-temp}
                }
                case 4  =>{if(odts.dist4>0){
                  val rem:Float = st.dist4-st.split4
                  val temp =if (odts.dist4 <= rem) odts.dist4  else rem
                  odts.dist4=odts.dist4-temp
                  st.dist4 = st.dist4 - temp;st.dist = st.dist - temp
                  order.assignedStock = order.assignedStock - temp
                  order.remStock = order.remStock + temp
                  remStk=remStk-temp}
                }
              }
            }
            
            
          }
         
        }
      })
    })
    }//break
    var newDistST=if(count>0)sptMap.foldLeft(0f)((a,b)=>a+b._2) else 0f
    breakable{
    for(ord <- lstOrders){
      if(ord.remStock>0){
       if (newDistST == 0)  break 
        var distQty = if (newDistST >= ord.remStock) ord.remStock else newDistST
            distQty = getCeiled2MOQ(distQty, moq, moqFlag)
            var emptyStBase = CalcStoreBaseEntity(fSt.storeId, 0, 0, 0, 0)
            var lstOrdSt = ordAllStMap.get(ord.orderNo).getOrElse(List(emptyStBase))
            var sOrdSt = {
              val fStBase = lstOrdSt.filter(_.storeId == fSt.storeId)
              if (fStBase.size > 0) fStBase.head else emptyStBase
            }
            var sOrd = lstOrders.filter(_.orderNo == ord.orderNo).head
            fSt = doDistToSplits(fSt, sOrdSt, moq, moqFlag, distQty,tourlist,tourmap,sptMap)
            fSt.dist = fSt.dist1 + fSt.dist2 + fSt.dist3 + fSt.dist4
            sOrd.assignedStock = getOneDicimal(sOrd.assignedStock + distQty)
            sOrd.remStock = getOneDicimal(sOrd.remStock - distQty)
           
            lstOrdSt = lstOrdSt.filterNot(_.storeId == fSt.storeId)
            lstOrdSt = lstOrdSt.+:(sOrdSt)
            ordAllStMap += ord.orderNo -> lstOrdSt
            newDistST = newDistST - distQty
      }
    }
    }
        }//list loop
        (lst,newDist)
   }//end
  
  private def doCalcForSingleDCSplit(calcDistEntity: CalcDistributionEntity, isSACalc: Boolean, flag: Boolean=false,isKey:Boolean=false, isAutoExpAllowed: Boolean = false,tourlist:ListBuffer[Boolean]=null,tourmap:Map[Int,(Int,Int,Int,Int)]=null): CalcDistributionEntity = {
    val issplit = if(tourlist!=null&&tourlist(0)) true else false
    val excludetours4push = (tourlist(1),tourlist(2),tourlist(3),tourlist(4))
    var iskey=isKey
    var isAllFactorDist = false
    var cbDistEntity = calcDistEntity
    val moq = calcDistEntity.moq
    val moqFlag = calcDistEntity.moqFlag
    var lstStores = (isKey,flag) match {
      case (true,true)=> {var sl = calcDistEntity.storeInfo.getOrElse(List()).sortBy { x => -x.shareValue } ;sl.sortBy { x => x.BC } } 
      case (true,false)=> {calcDistEntity.storeInfo.getOrElse(List()).sortBy { x => -x.shareValue } }
      case (false,true)=> calcDistEntity.storeInfo.getOrElse(List()).sortBy { x => x.BC }
      case (false,false)=> calcDistEntity.storeInfo.getOrElse(List())
    }
   
    
    var lstOrders = calcDistEntity.ordInfo.getOrElse(List())
    var ordAllStMap = cbDistEntity.ordStMap
    var prevDistToDC = getDistForDC(ordAllStMap)
    var isDiffDistribution = false
    cbDistEntity.distQty = getPossibleDist(cbDistEntity.remQty, cbDistEntity.distQty, moq, moqFlag)
    val processed = isSACalc match {
      case true => cbDistEntity.distQty >= 0
      case false => cbDistEntity.distQty >= 0 && cbDistEntity.distQty != prevDistToDC
    }
    //Changed for IM 20728170
    if (processed) {
      if (!isSACalc) clearNegativeRemStockFromOrders(lstOrders, ordAllStMap, lstStores, moq, moqFlag)
      //    if(cbDistEntity.distQty > cbDistEntity.remQty) {
      //      cbDistEntity.distQty = getPossibleDist(prevDistToDC + cbDistEntity.remQty)
      //    } 
      // Fixed stores should be excluded from distribution
      var lstFixStores = (if(!isAutoExpAllowed)lstStores.filter(p => p.fixedStore == true) else  List[CalcStoreEntity]())
      var lstSpt = lstStores.diff(lstFixStores) //.sortWith((a, b) => (a.split1+a.split2+a.split3+a.split4) > (b.split1+b.split1+b.split1+b.split1))
      //Sum of store wish 
      val sumSpt = isSACalc match { case true => lstSpt.foldLeft(0f)((a, b) => { a + b.wish }); case false => lstSpt.foldLeft(0f)((a, b) => { a + (b.split1 + b.split2 + b.split3 + b.split4) }) }

      //Map to hold the % of share of each store based on the wish qty
      var stSpt1FMap = new HashMap[Int, Float]()
      val isPushAll = if (sumSpt == 0) true else false
      var lstSpt1 = if (sumSpt == 0) {
        if(isKey){
          val lst = lstSpt.filter(_.shareValue>0)
          lst.foreach { a =>stSpt1FMap += a.storeId -> a.shareValue}
          lst
          }
        else lstSpt
      } else {
        val ordSts =  if(isKey)lstSpt.filter(st => st.wish > 0 || st.shareValue>0).sortBy { -_.shareValue } else lstSpt.filter(st => st.wish > 0).sortWith((a, b) => a.wish > b.wish)
        val sumSpt1 = ordSts.foldLeft(0f)(_ + _.wish)
        val sumDist = ordSts.foldLeft(0f)(_ + _.dist)
        ordSts.foreach(a => {
          //QC17872 Distribution is not proper after the store import if we make any distribution         
          //        stSpt1FMap += a.storeId -> (a.wish - a.dist) * 100 / (sumSpt1 - sumDist)
          if(iskey) stSpt1FMap += a.storeId -> a.shareValue
          else stSpt1FMap += a.storeId -> (a.wish) * 100 / (sumSpt1)
        })
        ordSts
      }
//      var excludetourscount=0
      
      val tourStores=tourmap.filter(p=> lstSpt1.filter(_.storeId==(p._1)).size>0)
      val filterStores: (CalcStoreEntity => Boolean) = (st: CalcStoreEntity) => {
        if (tourStores.get(st.storeId).isEmpty) true
        else
          tourStores.get(st.storeId).map(f => {
            if (st.wish > 0) true
            else {
              if (f._1 == 1 && !excludetours4push._1) true
              else if (f._2 == 1 && !excludetours4push._2) true
              else if (f._3 == 1 && !excludetours4push._3) true
              else if (f._4 == 1 && !excludetours4push._4) true else false
            }
          }).get

      }
      lstSpt1 = lstSpt1.filter(filterStores(_))
      val orgListSpt1=lstSpt1
      
      //Check for duplicate store wish if so random distribution will be done for the left over stock 
      val containsDuplicates = lstSpt1.groupBy(a => a.dist1 + a.dist2 + a.dist3 + a.dist4).filter(_._2.size > 1).size > 0
      val lstSpt1Count = lstSpt1.size ///else lstSpt1.size+tourcount-excludetourscount-matchedstorescount
      val filtermoqtours: (CalcStoreEntity => Boolean) = (st: CalcStoreEntity) => {
          var t1 = false
          var t2 = false
          var t3 = false
          var t4 = false
          tourStores.get(st.storeId).map(f => {
            t1 = if (f._1 == 1 && ((st.wish==0&& !excludetours4push._1)||st.split1>0 )) st.dist1==0 else false
            t2 = if (f._2 == 1 && ((st.wish==0&& !excludetours4push._2)||st.split2>0 )) st.dist2==0 else false
            t3 = if (f._3 == 1 && ((st.wish==0&& !excludetours4push._3)||st.split3>0 )) st.dist3==0 else false
            t4 = if (f._4 == 1 && ((st.wish==0&& !excludetours4push._4)||st.split4>0 )) st.dist4==0 else false
          })
          if(tourStores.get(st.storeId).isEmpty) t1 =  st.dist1==0
          (t1 || t2 || t3 || t4)
        }
      var recalc =false
      //Get possible distribution based on MOQ and factor
      cbDistEntity.distQty = getPossibleDist(cbDistEntity.remQty, cbDistEntity.distQty, moq, moqFlag)
      //The distribution will be removed if any of the orders are un-checked stock details panel.
      if (!isSACalc) clearDistForRemovedOrders(lstOrders, ordAllStMap, lstStores)
      //compute the previous distribution for DC

      //arrive new distribution
      val newDist = if (isSACalc) cbDistEntity.distQty else cbDistEntity.distQty - prevDistToDC
      //val newDist = cbDistEntity.distQty - prevDistToDC
      var newDistToDC = if (newDist >= 0) { // && cbDistEntity.wishQty != 0
        newDist
      } else {
        //pull QTY remove previous distribution and make a fresh distribution
        lstOrders = clearDistForNonFixedStores(lstOrders, ordAllStMap, lstFixStores, isSACalc)
        //Clear Distribution from all non fixed stores
        clearStoreDist(lstSpt, isAutoExpAllowed)
        val fixedDistribution = lstFixStores.foldLeft(0f)(_ + _.dist)
        val actDistribution = cbDistEntity.distQty - fixedDistribution
        cbDistEntity.distQty = if (actDistribution >= 0) actDistribution else 0f
        cbDistEntity.distQty
      }
      newDistToDC = getPossibleDist(cbDistEntity.remQty, newDistToDC, moq, moqFlag)
//      if(cbDistEntity.remQty<newDistToDC) if(moqFlag)newDistToDC=newDistToDC-moq else 
//      {
//        newDistToDC=cbDistEntity.remQty 
//      }
	  //Check for one MOQ distribution is required or not
      var oneMoqRequired = lstSpt1.filter(_.dist1 == 0).size > 0
      var tmpNewDistDC = 0f
      var sum=0f
      var lstTourspt:List[CalcStoreEntity]=List()
      tourStores.foreach{f=> 
        lstSpt1.filter(_.storeId==(f._1)).foreach { stEntity => 
         var exSptMap:Map[Int,Float]=Map()
        if(excludetours4push._1 && f._2._1==1 && stEntity.split1>0 && stEntity.split1-stEntity.dist1>0 ) exSptMap=exSptMap+(1->(stEntity.split1-stEntity.dist1))
        if(excludetours4push._2 && f._2._2==1 && stEntity.split2>0 && stEntity.split2-stEntity.dist2>0 ) exSptMap=exSptMap+(2->(stEntity.split2-stEntity.dist2))
        if(excludetours4push._3 && f._2._3==1 && stEntity.split3>0 && stEntity.split3-stEntity.dist3>0 ) exSptMap=exSptMap+(3->(stEntity.split3-stEntity.dist3))
        if(excludetours4push._4 && f._2._4==1 && stEntity.split4>0 && stEntity.split4-stEntity.dist4>0 ) exSptMap=exSptMap+(4->(stEntity.split4-stEntity.dist4))
        var sqty=exSptMap.foldLeft(0f)((a,b)=>a+b._2)
        if(sqty>0)lstTourspt=lstTourspt++List(stEntity)
        sum=sum+sqty
        }
      }
      if (lstOrders.size > 0) lstOrders = calcRemStock(lstOrders,cbDistEntity.moq,cbDistEntity.moqFlag)
      //    cbDistEntity.remQty = lstOrders.foldLeft(0f)(_+_.remStock)
      if ( cbDistEntity.distQty >=cbDistEntity.wishQty  && prevDistToDC == 0) {
        //if wish and distribution is equal and previous distribution zero then make complete 
        // factor distribution
        isAllFactorDist = true
        
      }
      lstOrders = lstOrders.sortBy(_.deliveryDate)
      var isAdjCal=false
      //excluded stores should be assigned first
      if(sum>0 && lstTourspt.size>0){
        newDistToDC = if(newDistToDC<=sum) newDistToDC else { tmpNewDistDC=newDistToDC-sum ;sum}
        lstSpt1=lstTourspt
        breakable {
        for (ord <- lstOrders) {
          if (newDistToDC <= 0 || lstSpt1.size <= 0) break
          //main method for distribution of order
          val order = distOrder(ord)

        }
      }
      var resultList= adjustDistribution(lstTourspt,tourStores,excludetours4push,ordAllStMap,lstOrders) 
        lstSpt1 = lstTourspt filter( x=>  resultList._1.contains(x))
                newDistToDC = newDistToDC+resultList._2
                if(newDistToDC>0) isAdjCal=true
                breakable {
                  for (ord <- lstOrders) {
                    if (newDistToDC <= 0 || lstSpt1.size <= 0) break
                    //main method for distribution of order
                    val order = distOrder(ord)
                  }
                }
      isAdjCal=false
      }
      if(newDistToDC==0&&tmpNewDistDC!=0)newDistToDC=tmpNewDistDC
      lstSpt1=orgListSpt1//.filterNot { x => lstTourspt.contains(x) }
      breakable {
        for (ord <- lstOrders) {
          if (newDistToDC <= 0 || lstSpt1.size <= 0) break
          //main method for distribution of order
          val order = distOrder(ord)

        }
      }
      
      
      
      /*
*This method is main control method to make distribution from order.
*This will call other methods like factor doFactorDist, doOneMoqDist
*and doRandomDist       
 */
      def distOrder(ordToDist: CalcOrderEntity,recal:Boolean=false): CalcOrderEntity = {
        var ord = ordToDist
        if (ordToDist.remStock > 0) {
          //var ordRef = ordAllStMap.get(ord.orderNo)
          val previousDist = newDistToDC
          val maxQtyConsideredFromOrder= (ord.maxAllowedQty.isDefined  && (ord.remStock - ord.maxAllowedQty.get >= 0))  match { case true => ord.maxAllowedQty.get ; case false=>  ord.remStock}
          var fQty = if (maxQtyConsideredFromOrder - newDistToDC >= 0) newDistToDC else maxQtyConsideredFromOrder
          fQty = getPossibleDist(fQty, fQty, moq, moqFlag)
          var fStk = fQty
          if (cbDistEntity.moqFlag) fStk = getOneDicimal(fQty / moq)

          if (isAllFactorDist||recal) {
            //do complete factor distribution in order to get the wish and distribution same.
              ord = doFactorDist(ord, fStk)
            //          newDistToDC = newDistToDC - fStk * moq
          } else {
            // QC19602 Min of one MOQ should be given to ordered stores
            if (oneMoqRequired) ord = doOneMoqDist(ord, fStk)
            fStk = getOneDicimal(fStk - ((previousDist - newDistToDC) / getMoqQty(moq, moqFlag)))
            if (fStk > 0) {
              //compute the remainder
              // val remainder = getOneDicimal(fStk % lstSpt1.size)
              //if (remainder == 0 || fStk != remainder) {
              //do factor distribution by excluding remainder
              //fStk = fStk - remainder
              if(isKey && isSACalc) {
                 val ls = lstSpt1.filter { _.shareValue>0 }
                 if(fStk<=(ls.size * moq)/ getMoqQty(moq, moqFlag)) ord = doOneMoqDist(ord, fStk) 
                   else { ord = doOneMoqDist(ord, (ls.size * moq)/ getMoqQty(moq, moqFlag))  ; ord = doFactorDist(ord, newDistToDC/ getMoqQty(moq, moqFlag)) }
                 }
              else if (isKey && !isSACalc) {
                val ls = lstSpt1.filter { _.shareValue > 0 }
                if (fStk <= (ls.size * moq) / getMoqQty(moq, moqFlag)) ord = doOneMoqDist(ord, fStk)
                else {
                  if (!oneMoqRequired) ord = doOneMoqDist(ord, (ls.size * moq) / getMoqQty(moq, moqFlag))
                  fStk = (if (oneMoqRequired) fStk else fStk - (ls.size * moq) / getMoqQty(moq, moqFlag))
                  ord = doFactorDist(ord, fStk)
                }
              }
              else ord = doFactorDist(ord, fStk)

            }
          }
           if (newDistToDC <= moq && sumSpt!=0) {
          var resultList = clearExcessdistAndReassign(lstSpt1, ordAllStMap, lstOrders,moq,moqFlag, tourlist, tourmap)
            if(resultList._2>0&& !isAdjCal){
                lstSpt1 = lstSpt1 filterNot( x=>  resultList._1.contains(x))
                newDistToDC = newDistToDC+resultList._2
                if(lstSpt1.size>0) recalc=true
                breakable {
                  for (ord <- lstOrders) {
                    if (newDistToDC <= 0 || lstSpt1.size <= 0) break
                    //main method for distribution of order
                    val order = distOrder(ord,true)
                  }
                }
                recalc=false
           }
           }
        }
        ord
      }

      
      /*
* This is helper method for updating the order store distribution map.    
 */

      def updateOrderStoreMap(ord: CalcOrderEntity, st: CalcStoreEntity, fStk: Float) = {
        //get order reference
        var ordRef = ord.ordTyp match { case 0 => ordAllStMap.get(ord.orderNo); case 1 => ordAllStMap.get(ord.suppNr) }
        var lstStBase = List[CalcStoreBaseEntity]()
        var sbEntity = CalcStoreBaseEntity(st.storeId, fStk, 0, 0, 0)
        var store = st
        store.dist1 = getOneDicimal(store.dist1 + fStk)
        store.dist = store.dist1
        if (ordRef != None) {
          lstStBase = ordRef.get
          //filter for store order reference
          val lstFilter = lstStBase.filter(_.storeId == st.storeId)
          // if the reference found then update
          if (lstFilter.size > 0) {
            val sbE = lstFilter.head
            sbE.dist1 = getOneDicimal(sbE.dist1 + fStk)
            //          lstStBase.remove(_.storeId == st.storeId)
            //          lstStBase.+:(sbEntity)
          } else {
            lstStBase = lstStBase.+:(sbEntity)
          }
        } else {
          //add new order reference
          lstStBase = lstStBase.+:(sbEntity)
        }
        newDistToDC = newDistToDC - fStk
        ord.assignedStock = getOneDicimal(ord.assignedStock + fStk)
        ord.remStock = getOneDicimal(ord.remStock - fStk)
        ordAllStMap += ord.orderNo -> lstStBase
        //      lstStores.remove(_.storeId == st.storeId)
        //      lstStores.+:(store)
      }
      
      def updateOrderStoreMap4tours(ord: CalcOrderEntity, st: CalcStoreEntity, fStk: Float) = {
        //get order reference
        var ordRef = ord.ordTyp match { case 0 => ordAllStMap.get(ord.orderNo); case 1 => ordAllStMap.get(ord.suppNr) }
        var lstStBase = List[CalcStoreBaseEntity]()
        var sbEntity = CalcStoreBaseEntity(st.storeId, fStk, 0, 0, 0)
        var store = st
        if (ordRef != None) {
          lstStBase = ordRef.get
          //filter for store order reference
          val lstFilter = lstStBase.filter(_.storeId == st.storeId)
          // if the reference found then update
          if (lstFilter.size > 0) {
            val sbE = lstFilter.head
//            sbE.dist1 = getOneDicimal(sbE.dist1 + fStk)
            doDistToSplits(store, sbE, moq, moqFlag, fStk, tourlist, tourmap) 
            store.dist = store.dist1+store.dist2+store.dist3+store.dist4
          } else {
            lstStBase = lstStBase.+:(sbEntity)
          }
        } else {
          //add new order reference
          lstStBase = lstStBase.+:(sbEntity)
        }
        newDistToDC = newDistToDC - fStk
        ord.assignedStock = getOneDicimal(ord.assignedStock + fStk)
        ord.remStock = getOneDicimal(ord.remStock - fStk)
        ordAllStMap += ord.orderNo -> lstStBase
      }
      
      /*
* This method is used to perform the factor distribution.
*/
      def doFactorDist(ord: CalcOrderEntity, dQty: Float): CalcOrderEntity = {
        var distStk = dQty
        if (moqFlag) distStk = getOneDicimal(distStk * moq)
        var actDist = distStk
        val stCount = lstSpt1.size
        val stList = lstSpt1
        var factTQty = 0f
        lstSpt1.foreach(st => {
          if (actDist > 0 && newDistToDC > 0) {
            //get the factor form factor map computed earlier and round the quantity
            var fStk: Float = 0f
            if (isPushAll)
              if(iskey) fStk = getOneDicimal(distStk * stSpt1FMap.get(st.storeId).getOrElse(0f) / 100)
                else fStk = getOneDicimal(distStk / stCount)
            else if(recalc) fStk = getOneDicimal(distStk / stCount)
            else
              fStk = getOneDicimal(distStk * stSpt1FMap.get(st.storeId).getOrElse(0f) / 100)
            /*
         * The store share may not match with MOQ so the below will adjust 
         * it to next MOQ in this case there is a chance that the remaining 
         * quantity may not be sufficient so call checkQty() to adjust the 
         * quantity according to the remaining stock.  
         */
            fStk = getCeiled2MOQ(fStk, moq, moqFlag)
            fStk = checkQty(ord.remStock, fStk, moq, moqFlag)
            //          if(fStk == 0) actDist = 0f
            //Changed for IM 20728170
            //QC 18839 the store wish is not fulfilled if the store has already some previous distribution
            //while applying the % of share we should check if we are giving more than wish of store.
            val stTotalWish = stList.foldLeft(0f)(_ + _.wish)
            val stTotalDist = stList.foldLeft(0f)(_ + _.dist)
            if (fStk + st.dist > st.wish && stTotalDist < stTotalWish) fStk = fStk - (fStk + st.dist - st.wish)
            factTQty += fStk
            if (fStk > 0) {
              if (tourStores.contains(st.storeId)) updateOrderStoreMap4tours(ord,st,fStk) else updateOrderStoreMap(ord, st, fStk)
              actDist = actDist - fStk
            }
          }
        })
        //      !!!!!important while rounding there might be rounding difference
        //      so compute rounding difference and for the difference call one MOQ distribution
        val roundDiff = getOneDicimal(actDist / getMoqQty(moq, moqFlag))
        if (roundDiff > 0) {
          isDiffDistribution = true
          ((roundDiff - lstSpt1Count) >= 0 && factTQty > 0) match {
            case true => doFactorDist(ord, roundDiff)
            case false => doOneMoqDist(ord, roundDiff)
          }
        }
        ord
      }

      /*
 * This method is used to check whether one MOQ distribution is required or not
 * also checks the possibility whether one MOQ cab be given to all stores. If not 
 * possible then the the random distribution is called. This is a recursive function 
 *   
 */
      def getStoreToursCountandConditions(st:CalcStoreEntity):(Int,Boolean) ={
        
          var tmoqcnt=0
            val lts= tourStores.get(st.storeId).map(f=> {
              if(f._1==1 && ((st.wish==0&& !excludetours4push._1)||st.split1>0 ))tmoqcnt=tmoqcnt+1
              if(f._2==1 && ((st.wish==0&& !excludetours4push._2)||st.split2>0 ))tmoqcnt=tmoqcnt+1
              if(f._3==1 && ((st.wish==0&& !excludetours4push._3)||st.split3>0 ))tmoqcnt=tmoqcnt+1
              if(f._4==1 && ((st.wish==0&& !excludetours4push._4)||st.split4>0 ))tmoqcnt=tmoqcnt+1
            })
            
            var t1=false
            var t2=false
            var t3=false
            var t4=false
            tourStores.get(st.storeId).map(f=>{
             t1= if(f._1==1 )st.split1>0  else false
             t2= if(f._2==1 )st.split2> 0 else false
             t3= if(f._3==1 )st.split3>0 else false
             t4= if(f._4==1 )st.split4> 0 else false
            })
            if(tourStores.get(st.storeId).isEmpty) t1=st.split1>0 || st.wish>0
            var cond1 = if(t1||t2||t3||t4)true else false
            
            
            (tmoqcnt, cond1)
      }
      
           
      def doOneMoqDist(ord: CalcOrderEntity, distStk: Float): CalcOrderEntity = {

         val filtertours: (CalcStoreEntity => Boolean) = (st: CalcStoreEntity) => {
          var t1 = false
          var t2 = false
          var t3 = false
          var t4 = false
          tourStores.get(st.storeId).map(f => {
            t1 = if (f._1 == 1 ) st.dist1 < st.split1 else false
            t2 = if (f._2 == 1 ) st.dist2 < st.split2 else false
            t3 = if (f._3 == 1 ) st.dist3 < st.split3 else false
            t4 = if (f._4 == 1 ) st.dist4 < st.split4 else false
          })
          if(tourStores.get(st.storeId).isEmpty) t1 =  st.dist1 < st.split1
          (t1 || t2 || t3 || t4)
        }
         
        var order = ord
        var stk = distStk
        if (moqFlag) stk = getOneDicimal(stk * moq)
        
        if (stk - newDistToDC > 0) stk = newDistToDC
        stk = checkQty(ord.remStock, stk, moq, moqFlag)
        var oneMoq4St = getOneDicimal(lstSpt1Count * moq)
        val filteredstores=lstSpt1.filterNot(x => tourStores.contains(x.storeId)).filter(filtermoqtours(_))
        val filtertourspt=lstSpt1.filter(x => tourStores.contains(x.storeId)).filter(filtermoqtours(_))
        val stsWithLessDistTours = lstSpt1.filter(filtertours(_))
        val lst=  (filteredstores++filtertourspt).sortBy { _.storeId }
        var oneMoqSts = if(iskey){if(flag) {lst.sortBy {- _.shareValue}.sortBy { x => x.BC } } else lst.sortBy { -_.shareValue } } 
                              else if(flag)lst.sortBy { x => x.BC }  else lst
                              
        val oneMoqStList = if (oneMoqSts.size > 0) oneMoqSts else { oneMoqRequired = false; lstSpt1 }
        
        val stsWithLessDist = isSACalc match { case true => lstSpt1.filter(st => st.dist1 < st.wish); case false => lstSpt1.filter(st => st.dist1 < st.split1) }
        val stsWithLessDist1 = (stsWithLessDistTours) 
                                      
        
        if (!moqFlag && !oneMoqRequired) {
          oneMoq4St = lstSpt1Count
        }
        if (stk - oneMoq4St >= 0 && lstSpt1.size == lstSpt1.filter(filtermoqtours(_)).size) {
           
          if(oneMoqStList.filter { getStoreToursCountandConditions(_)._2 }.size>0)
           oneMoqStList.filter { getStoreToursCountandConditions(_)._2 }.foreach(st => {
            if (tourStores.contains(st.storeId)) {
             updateOrderStoreMap4tours(ord, st, moq ); stk = stk - moq  
            } else updateOrderStoreMap(ord, st, moq); stk = stk - moq
          })
          else
            oneMoqStList.foreach(st => {
             if (tourStores.contains(st.storeId)) { 
               updateOrderStoreMap4tours(ord, st, moq ); stk = stk - moq 
            } else 
            updateOrderStoreMap(ord, st, moq); stk = stk - moq
          })
          
        } else {
          //list.distinct.size != list.size
          stk = checkQty(order.remStock, stk, moq, moqFlag)
           /* here getMoqQty1 used for decimal calc and moq flag false cases as for moq falg false case also we should use moq for kg piece*/            
           if (stk > 0 && stk >= getMoqQty(moq, moqFlag)) {
            if (containsDuplicates && stsWithLessDist1.size == 0) {
              val rndOrd = doRandomDist(ord, stk)
              if(rndOrd.maxAllowedQty.isDefined && rndOrd.maxAllowedQty.get - rndOrd.assignedStock >=0 && !isKey) stk = rndOrd.maxAllowedQty.get - rndOrd.assignedStock
              else if(rndOrd.maxAllowedQty.isDefined) stk = 0
              else if(isKey && !isSACalc) stk=0
            } else {
              val lstDistSts = {
                if (sumSpt > 0 && stsWithLessDist1.size > 0) stsWithLessDist1
                else if (oneMoqSts.size > 0) oneMoqSts else {if(iskey){if(lstSpt1.filter(_.shareValue>0).size>0)lstSpt1.filter(_.shareValue>0) else{stk=0;List()} }else lstSpt1}
              }
              lstDistSts.sortWith((a, b) => a.wish > b.wish).foreach(st => {
                if (stk > 0) {
                   if (tourStores.contains(st.storeId)) updateOrderStoreMap4tours(ord,st,moq)
                   else updateOrderStoreMap(ord, st, moq)
                  stk = getOneDicimal(stk - moq)
                }
              })
            }
          }
        }
        if ((lstSpt1.filter(filtermoqtours(_)).size > 0 || isDiffDistribution) && stk > 0) doOneMoqDist(ord, stk)
        if((lstSpt1.filter(st => st.dist1 < st.wish).size>0) && iskey && isSACalc && stk>0) doOneMoqDist(ord, stk)
        
        ord
      }
      
      /*
* This method is used for random distribution. The util.Random.Shuffle take is used to 
 * arrive the number of store objects should be part of random distribution.
*/
      def doRandomDist(ord: CalcOrderEntity, distStk: Float): CalcOrderEntity = {
        var order = ord
        var dQty = checkQty(ord.remStock, distStk, moq, moqFlag)
        var rndSt = if (moqFlag) getOneDicimal(dQty / moq).toInt else dQty.toInt
        var nonDistSts = {
          val zeroSts = {
            //QC17872 Distribution is not proper after the store import if we make any distribution
            if (sumSpt == 0){ if(iskey)  lstSpt1.filter(_.shareValue>0) else lstSpt1.filter(filtermoqtours(_)) } else lstSpt1.filter(st => st.wish - st.dist > 0)
          }
          if (zeroSts.size > 0) zeroSts else lstSpt1
        }
//        var lstRandom = nonDistSts intersect (util.Random.(nonDistSts) take rndSt)
      var lstRandom =   if(iskey){ if(flag) { (nonDistSts intersect (nonDistSts.filter(_.shareValue>0).sortBy (- _.shareValue).sortBy { x => x.BC } take rndSt) ) } 
      else (nonDistSts intersect (nonDistSts.filter(_.shareValue>0).sortBy (- _.shareValue)  take rndSt) )}
      else if(flag){nonDistSts intersect (nonDistSts.sortBy { x => x.BC } take rndSt)}
      else (nonDistSts intersect (util.Random.shuffle(nonDistSts) take rndSt))
      
      if (lstRandom.size == 0 && iskey)  lstRandom = nonDistSts intersect (util.Random.shuffle(nonDistSts) take rndSt)
      
      if (lstRandom.size > 0) {
          breakable {
            for (rSt <- lstRandom) {
              if (dQty == 0) break
              if ((filtermoqtours(rSt) || moqFlag) && dQty >= moq) {
                dQty = getOneDicimal(dQty - moq)
               if (tourStores.contains(rSt.storeId)) updateOrderStoreMap4tours(ord,rSt,moq) else updateOrderStoreMap(ord, rSt, moq)
              } else {
                if (dQty > 0) {
                  dQty = getOneDicimal(dQty - 1f)
                 if (tourStores.contains(rSt.storeId)) updateOrderStoreMap4tours(ord,rSt,moq) else updateOrderStoreMap(ord, rSt, 1f)
                }
              }
            }
          }
          if(iskey && isSACalc) dQty=0
          if (dQty > 0 ) order = doRandomDist(order, dQty)
        }
        order
      }
      // Finally update the distribution entity with updated values
      cbDistEntity.storeInfo = Option(lstStores)
      cbDistEntity.ordStMap = ordAllStMap
      cbDistEntity.ordInfo = Option(lstOrders)
      /**Only particular DC's  distribution*/
      cbDistEntity.distQty = if (isSACalc) lstStores.foldLeft(0f)(_ + _.dist) else getDistForDC(ordAllStMap)
      cbDistEntity.remQty = lstOrders.foldLeft(0f)(_ + _.remStock) //cbDistEntity.remQty - tmpNewDistDC
      cbDistEntity.isCalcRequired = false
    } else {
      cbDistEntity.distQty = if (isSACalc) lstStores.foldLeft(0f)(_ + _.dist) else getDistForDC(ordAllStMap)
    }
    cbDistEntity
  
  }
  
  /*
* This method is used clear the distribution in case the orders and modified
* i.e. when orders removed which are used in distribution or when pull distribution 
 * is done this is used only for automatic distribution at DC level. 
 */
  //!!!!!!!!Test is finished  
  def clearDistForRemovedOrders(ordLst: List[CalcOrderEntity], oSMap: Map[Long, List[CalcStoreBaseEntity]], lstStores: List[CalcStoreEntity]) = {
    var lstOrders = ordLst
    var ordAllStMap = oSMap
    ordAllStMap.foreach(oStM => {
      var ordFilter = lstOrders.filter(_.orderNo == oStM._1)
      var oDTS = oStM._2
      if (ordFilter.size == 0) {
        oDTS.foreach(odts => {
          var st = lstStores.filter(st => st.storeId == odts.storeId)
          if (st.size > 0) {
            var store = st.head
            store.dist1 = store.dist1 - odts.dist1
            store.dist2 = store.dist2 - odts.dist2
            store.dist3 = store.dist3 - odts.dist3
            store.dist4 = store.dist4 - odts.dist4
          }
          odts.dist1 = 0
          odts.dist2 = 0
          odts.dist3 = 0
          odts.dist4 = 0
        })
      }
    })
  }

  /*
  * This method is used clear negative remaining stock from orders
  * !!!!Here only Split1 is considered!!!!!  
 */
  //!!!!!!!!Test is finished  
  def clearNegativeRemStockFromOrders(ordLst: List[CalcOrderEntity], oSMap: Map[Long, List[CalcStoreBaseEntity]], lstStores: List[CalcStoreEntity], moq: Float, moqFlag: Boolean) = {
    var lstOrders = ordLst.filter(_.remStock < 0)
    var ordAllStMap = oSMap
    var stSplits = List[CalcStoreBaseEntity]()
    var remStock = 0f
    var removeQty = 0f
    var remQty=0f
    var st: CalcStoreEntity = null
    if (lstOrders.size > 0) {
      lstOrders.foreach(ord => {
        stSplits = ordAllStMap.get(ord.orderNo).get
        remStock = abs(ord.remStock)
        //remove from splits and update the order accordingly
        breakable {
          stSplits.foreach(sp => {
            if (remStock <= 0) break;
            //QC 31192 STAS Calculation store level distribution result was strange in ES_MCC
//            removeQty = if (sp.dist1 >= remStock) remStock else sp.dist1
            var qDTS = sp.dist1 + sp.dist2 + sp.dist3 + sp.dist4
            removeQty = getCeiled2MOQ(if (qDTS >= remStock) remStock else qDTS, moq, moqFlag)
             remQty = removeQty
            st = lstStores.filter(_.storeId == sp.storeId).head
//            sp.dist1 = sp.dist1 - removeQty
//            st.dist1 = st.dist1 - removeQty
//            ord.assignedStock = ord.assignedStock - removeQty
//            remStock = remStock - removeQty
            if (removeQty >= qDTS) {
                  st.dist1 = st.dist1 - sp.dist1
                  st.dist2 = st.dist2 - sp.dist2
                  st.dist3 = st.dist3 - sp.dist3
                  st.dist4 = st.dist4 - sp.dist4
                  sp.dist1 = 0
                  sp.dist2 = 0
                  sp.dist3 = 0
                  sp.dist4 = 0
                  removeQty = removeQty - qDTS
                } else {
                  if (sp.dist4 >= removeQty) {
                   sp.dist4 = sp.dist4 - removeQty
                    st.dist4 = st.dist4 - removeQty
                    removeQty = 0
                  } else {
                    removeQty = removeQty - sp.dist4
                    st.dist4 = st.dist4 - sp.dist4
                    sp.dist4 = 0
                    if (sp.dist3 >= removeQty) {
                      st.dist3 = st.dist3 - removeQty
                      sp.dist3 = sp.dist3 - removeQty//stBase.dist3
                      removeQty = 0
                    } else {
                      removeQty = removeQty - sp.dist3
                      st.dist3 = st.dist3 - sp.dist3
                      sp.dist3 = 0
                      if (sp.dist2 >= removeQty) {
                        st.dist2 = st.dist2 - removeQty
                        sp.dist2 = sp.dist2 - removeQty//st.dist2
                        removeQty = 0
                      } else {
                        removeQty = removeQty - sp.dist2
                        st.dist2 = st.dist2 - sp.dist2
                        sp.dist2 = 0
                        if (sp.dist1 >= removeQty) {
                          st.dist1 = st.dist1 - removeQty
                          sp.dist1 = sp.dist1 - removeQty
                          removeQty = 0
                        } else {
                          removeQty = removeQty - sp.dist1
                          st.dist1 = st.dist1 - sp.dist1
                          sp.dist1 = 0
                        }
                      }
                    }
                  }
                }
            ord.assignedStock = ord.assignedStock - (remQty-removeQty)
          //  st.dist = st.dist1 + st.dist2 + st.dist3 + st.dist4
            remStock = remStock - (remQty-removeQty)
            remQty = removeQty
          })
        }
      })
    }
    //    ordAllStMap.foreach(oStM => {
    //      var ordFilter = lstOrders.filter(_.orderNo == oStM._1)
    //      var oDTS = oStM._2
    //      if (ordFilter.size == 0) {
    //        oDTS.foreach(odts => {
    //          var st = lstStores.filter(st=>st.storeId==odts.storeId)
    //          if(st.size > 0) {
    //            var store = st.head
    //            store.dist1=store.dist1 - odts.dist1
    //            store.dist2=store.dist2 - odts.dist2
    //            store.dist3=store.dist3 - odts.dist3
    //            store.dist4=store.dist4 - odts.dist4
    //          }
    //          odts.dist1 = 0
    //          odts.dist2 = 0
    //          odts.dist3 = 0
    //          odts.dist4 = 0
    //        })
    //      } 
    //    })
  }

  /*
* This method is used clear the distribution in case the orders and modified
* i.e. when orders removed which are used in distribution or when pull distribution 
 * is done this is used only for automatic distribution at DC level. 
 */
  //!!!!!!!!Test is finished  
  def clearCompleteDistribution(oSMap: Map[Int, List[CalcStoreBaseEntity]]) = {
    var ordAllStMap = oSMap
    ordAllStMap.foreach(oStM => {
      var oDTS = oStM._2
      oDTS.foreach(odts => {
        odts.dist1 = 0
        odts.dist2 = 0
        odts.dist3 = 0
        odts.dist4 = 0
      })
    })
  }

  def clearSplitDists(ordLst: List[CalcOrderEntity], oSMap: Map[Long, List[CalcStoreBaseEntity]], st: CalcStoreEntity){
    var lstOrders = ordLst
    var ordAllStMap = oSMap
    
    ordAllStMap.foreach(oStM => {
          var ordFilter = lstOrders.filter(_.orderNo == oStM._1)
          var oDTS = oStM._2
          if (ordFilter.size >0) {
            oDTS.foreach(odts => {
              if(st.storeId==odts.storeId) {
                var store = st
                store.dist1=store.dist1 - odts.dist1
                store.dist2=store.dist2 - odts.dist2
                store.dist3=store.dist3 - odts.dist3
                store.dist4=store.dist4 - odts.dist4
                var order =ordFilter.head
            var distFromOrder = odts.dist1 + odts.dist2 + odts.dist3 + odts.dist4
            order.assignedStock = order.assignedStock - distFromOrder
            order.remStock = order.remStock + distFromOrder
            
              odts.dist1 = 0
              odts.dist2 = 0
              odts.dist3 = 0
              odts.dist4 = 0
              }
              
            })
          } 
        })
  }
  /*
* This method is used clear the distribution in case the orders and modified
* i.e. when orders removed which are used in distribution or when pull distribution 
 * is done this is used only for automatic distribution at DC level. 
 */
  //!!!!!!!!Test is finished  
  def clearDistForNonFixedStores(ordLst: List[CalcOrderEntity], oSMap: Map[Long, List[CalcStoreBaseEntity]], fixStores: List[CalcStoreEntity], isSACalc: Boolean,isNegativeDistAutoExp:Boolean =false) = {
    var lstOrders = ordLst
    var ordAllStMap = oSMap
    ordAllStMap.foreach(oStM => {
      var ordFilter = lstOrders.filter(_.orderNo == oStM._1)
      if (isSACalc && ordFilter.isEmpty) ordFilter = lstOrders.filter(_.suppNr == oStM._1)
      var oDTSLst = oStM._2
      oDTSLst.foreach(odts => {
        var isFixedStore = fixStores.filter(_.storeId == odts.storeId).size > 0
        if (!isFixedStore || isNegativeDistAutoExp) {
          if (ordFilter.size > 0) {
            var order = ordFilter.head
            var distFromOrder = odts.dist1 + odts.dist2 + odts.dist3 + odts.dist4
            order.assignedStock = order.assignedStock - distFromOrder
            order.remStock = order.remStock + distFromOrder
            //            lstOrders.remove(_.orderNo == oStM._1)
            //            lstOrders.+:(order)
          }
          odts.dist1 = 0
          odts.dist2 = 0
          odts.dist3 = 0
          odts.dist4 = 0
        }
      })
    })
    lstOrders
  }

  def clearStoreDist(lstStores: List[CalcStoreEntity], isAutoExpAllowed: Boolean = false, isNegativeDistAutoExp:Boolean = false) = {
    lstStores.foreach(st => {
      if (!st.fixedStore) {
        if(isNegativeDistAutoExp) st.akt_menge = (st.dist1+ st.dist2 + st.dist3 + st.dist4)
        st.dist = 0
        st.dist1 = 0
        st.dist2 = 0
        st.dist3 = 0
        st.dist4 = 0
      }else if ((isAutoExpAllowed || isNegativeDistAutoExp) && st.fixedStore) {
        st.akt_menge = (st.dist1+ st.dist2 + st.dist3 + st.dist4)
        st.dist = 0
        st.dist1 = 0
        st.dist2 = 0
        st.dist3 = 0
        st.dist4 = 0

      }
    })
    lstStores
  }

  def getMoqQty(moq: Float, moqFlag: Boolean): Float = if (moqFlag) moq else  1f

  /*
* This method is used to calculate the distribution for all given 
 * stores.  
 */
 def doCalcForStore(calcInputEntity: CalcBaseEntity,ords4NewToOld:Boolean = false, isAutoExpAllowed: Boolean = false,tourlist:ListBuffer[Boolean]=ListBuffer(false),tourmap:Map[Int,(Int,Int,Int,Int)]=null, isBoxArtCal :Boolean = false, isZeroMoq :Boolean = false): CalcBaseEntity = {
    var cbEntity = calcInputEntity
    var lstDC = cbEntity.distEntity
    lstDC.foreach(dc => {
      var dcDist = dc
      var lstStores = dc.storeInfo.get
      var lstOrders = dc.ordInfo.getOrElse(List())
      val tempOrders = dc.ordInfo.get
      var ordStMap = dc.ordStMap
      val moq = dc.moq
      // var isZeroMoq = if(moq==0f)true else false
      val moqFlag = dc.moqFlag
      if (lstStores.size > 0) {
        //Round the distribution to the next MOQ 
        lstStores.foreach(st => {
          if (st.dist < 0) st.dist = getPrevDistToSt(st.storeId, ordStMap)
          if(isZeroMoq) st.dist =  st.dist
          else st.dist = if(!isBoxArtCal)getRounded2MOQ(st.dist, moq, moqFlag) else st.dist
        })
        clearDistForRemovedOrders(lstOrders, ordStMap, lstStores)
        lstOrders = calcRemStock(lstOrders,moq,moqFlag,isZeroMoq=isZeroMoq)
        dcDist.remQty = lstOrders.foldLeft(0f)(_ + _.remStock)
        val prevDCDist = getDistForDC(ordStMap,isZeroMoq=isZeroMoq)
        //Calculate the current total distribution
        val totStDist = getTwoDicimal1(lstStores.foldLeft(0f)(_ + _.dist))
        //Calculate the new distribution value can be positive or negative
        val newStsDist = getTwoDicimal1(totStDist - prevDCDist)
        //Arrive DC remaining quantity DC remaining QTY + previous distribution - current stores distribution 
        dcDist.remQty = getTwoDicimal1(dcDist.remQty + prevDCDist - totStDist)
        //Changed for IM 20728170
        if (dcDist.remQty >= 0 || (dcDist.remQty < 0 && totStDist == 0)) {
          //Check for orders having negative stock and try to adjust from other orders if stock is available
          clearNegativeRemStockFromOrders(lstOrders, ordStMap, lstStores, moq, moqFlag)
          //Calculate the remaining stock  
          lstOrders = calcRemStock(lstOrders, moq,moqFlag,isZeroMoq=isZeroMoq)
          dcDist.remQty = lstOrders.foldLeft(0f)(_ + _.remStock)
          //no calculation
          //      val newStsDist = lstStores.foldLeft(0f)((a, b) =>  a + (b.dist - getPrevDistToSt(b.storeId, ordStMap)))

          /*
         * Sort the stores in such a way first take the stores which has QTY reduced 
         * in order to add this stock into remaining stock
         */
          var fixedStores = (if(!isAutoExpAllowed)lstStores.filter(_.fixedStore == true).sortWith((a, b) => {
            val a_diff = a.dist1 + a.dist2 + a.dist3 + a.dist4 - a.dist
            val b_diff = b.dist1 + b.dist2 + b.dist3 + b.dist4 - b.dist
            a_diff > b_diff && a_diff > 0
          })else List[CalcStoreEntity]())
          
          var nonFixedStores = lstStores.diff(fixedStores).sortWith((a, b) => {
            val a_diff = a.dist1 + a.dist2 + a.dist3 + a.dist4 - a.dist
            val b_diff = b.dist1 + b.dist2 + b.dist3 + b.dist4 - b.dist
            a_diff > b_diff && a_diff > 0
          })
          if (fixedStores.size > 0) {
            fixedStores.foreach(fSt => {
              dcDist = doDistToStore(dcDist, fSt,ords4NewToOld,tourlist,tourmap)
            })
          }
          //Changed for IM 20728170
          if (nonFixedStores.size > 0) {
            nonFixedStores.foreach(fSt => {
              if (dcDist.isCalcRequired == true
                || (dcDist.isCalcRequired == false && (fSt.dist != fSt.dist1 + fSt.dist2 + fSt.dist3 + fSt.dist4 || fSt.dist == 0)))
                dcDist = doDistToStore(dcDist, fSt,ords4NewToOld,tourlist,tourmap,isBoxArtCal=isBoxArtCal,isZeroMoq=isZeroMoq)
            })
          }
          //          lstDC.remove(_.dcNr == dc.dcNr)
          dcDist.isCalcRequired = false
          //          lstDC.+:(dcDist)
          cbEntity.distEntity = lstDC
        }
      }
    })
    cbEntity.distQty = cbEntity.distEntity.foldLeft(0f)(_ + _.distQty)
    cbEntity.remQty = cbEntity.distEntity.foldLeft(0f)(_ + _.remQty)
    cbEntity
  }

  def check4pushQtyInExcludedStores(st: CalcStoreEntity,stBase:CalcStoreBaseEntity,ordLst:List[CalcOrderEntity]
  ,ordStMap:HashMap[Long, List[CalcStoreBaseEntity]],moq:Float,moqFlag:Boolean,tourlist:ListBuffer[Boolean]=null,tourmap:Map[Int,(Int,Int,Int,Int)]=null) ={
    var stEntity = st
    var fSt=stEntity
    var stBaseEntity = stBase
    var lstOrders = ordLst
    var ordAllStMap = ordStMap
    var sptMap:Map[Int,Float]=Map()
    var tSptQty=0f
    var count=0
    var excludetours4push:(Boolean,Boolean,Boolean,Boolean) = (false,false,false,false)
    if(tourlist!=null && tourlist(0) && tourmap !=null && tourmap.get(st.storeId)!=None) {
        excludetours4push = (tourlist(1),tourlist(2),tourlist(3),tourlist(4))
        tourmap.get(st.storeId).map(f => {
          if(!excludetours4push._1 && f._1==1 && stEntity.split1>0)count=count+1
          if(!excludetours4push._2 && f._2==1 && stEntity.split2>0)count=count+1
          if(!excludetours4push._3 && f._3==1 && stEntity.split3>0)count=count+1
          if(!excludetours4push._4 && f._4==1 && stEntity.split4>0)count=count+1
//        count = Map(1 -> stEntity.split1, 2 -> stEntity.split2, 3 -> stEntity.split3, 4 -> stEntity.split4).filter(_._2 > 0).size
        if(excludetours4push._1 && f._1==1 && stEntity.split1>0 && stEntity.dist1-stEntity.split1>0 ) sptMap=sptMap+(1->(stEntity.dist1-stEntity.split1))
        if(excludetours4push._2 && f._2==1 && stEntity.split2>0 && stEntity.dist2-stEntity.split2>0 ) sptMap=sptMap+(2->(stEntity.dist2-stEntity.split2))
        if(excludetours4push._3 && f._3==1 && stEntity.split3>0 && stEntity.dist3-stEntity.split3>0 ) sptMap=sptMap+(3->(stEntity.dist3-stEntity.split3))
        if(excludetours4push._4 && f._4==1 && stEntity.split4>0 && stEntity.dist4-stEntity.split4>0 ) sptMap=sptMap+(4->(stEntity.dist4-stEntity.split4))
        tSptQty = sptMap.size
        })
       }
    
    var remStk = if(count>0&&tSptQty>0)sptMap.foldLeft(0f)((a,b)=>a+b._2) else 0
    breakable{
    ordAllStMap.foreach(oStM => {
      if(remStk==0)break
      var ordFilter = lstOrders.filter(_.orderNo == oStM._1)
      var oDTSLst = oStM._2
      oDTSLst.foreach(odts => {
        if (odts.storeId==st.storeId) {
          if (ordFilter.size > 0) {
            var order = ordFilter.head
            
            for(a<-sptMap if(remStk>0)){
              a._1 match{
                case 1 =>  {if(odts.dist1>0){
                  val rem:Float = stEntity.dist1-stEntity.split1
                  val temp =if (odts.dist1 <= rem) odts.dist1  else rem
                  odts.dist1=odts.dist1-temp
                  stEntity.dist1 = stEntity.dist1 - temp;stEntity.dist = stEntity.dist - temp
                  order.assignedStock = order.assignedStock - temp
                  order.remStock = order.remStock + temp
                  remStk=remStk-temp}
                }
                case 2 =>{if(odts.dist2>0){
                  val rem:Float = stEntity.dist2-stEntity.split2
                  val temp =if (odts.dist2 <= rem) odts.dist2  else rem
                  odts.dist2=odts.dist2-temp
                  stEntity.dist2 = stEntity.dist2 - temp;stEntity.dist = stEntity.dist - temp
                  order.assignedStock = order.assignedStock - temp
                  order.remStock = order.remStock + temp
                  remStk=remStk-temp}
                }
                case 3 =>{if(odts.dist3>0){
                  val rem:Float = stEntity.dist3-stEntity.split3
                  val temp =if (odts.dist3 <= rem) odts.dist3  else rem
                  odts.dist3=odts.dist3-temp
                  stEntity.dist3 = stEntity.dist3 - temp;stEntity.dist = stEntity.dist - temp
                  order.assignedStock = order.assignedStock - temp
                  order.remStock = order.remStock + temp
                  remStk=remStk-temp}
                }
                case 4  =>{if(odts.dist4>0){
                  val rem:Float = stEntity.dist4-stEntity.split4
                  val temp =if (odts.dist4 <= rem) odts.dist4  else rem
                  odts.dist4=odts.dist4-temp
                  stEntity.dist4 = stEntity.dist4 - temp;stEntity.dist = stEntity.dist - temp
                  order.assignedStock = order.assignedStock - temp
                  order.remStock = order.remStock + temp
                  remStk=remStk-temp}
                }
              }
            }
            
            
          }
         
        }
      })
    })
    }
    var newDist=if(count>0&&tSptQty>0)sptMap.foldLeft(0f)((a,b)=>a+b._2) else 0
    breakable{
    for(ord <- lstOrders){
      if(ord.remStock>0){
       if (newDist == 0)  break 
        var distQty = if (newDist >= ord.remStock) ord.remStock else newDist
            distQty = getCeiled2MOQ(distQty, moq, moqFlag)
            var emptyStBase = CalcStoreBaseEntity(fSt.storeId, 0, 0, 0, 0)
            var lstOrdSt = ordStMap.get(ord.orderNo).getOrElse(List(emptyStBase))
            var sOrdSt = {
              val fStBase = lstOrdSt.filter(_.storeId == fSt.storeId)
              if (fStBase.size > 0) fStBase.head else emptyStBase
            }
            var sOrd = lstOrders.filter(_.orderNo == ord.orderNo).head
            fSt = doDistToSplits(fSt, sOrdSt, moq, moqFlag, distQty,tourlist,tourmap,sptMap)
            fSt.dist = fSt.dist1 + fSt.dist2 + fSt.dist3 + fSt.dist4
            sOrd.assignedStock = getOneDicimal(sOrd.assignedStock + distQty)
            sOrd.remStock = getOneDicimal(sOrd.remStock - distQty)
           
            lstOrdSt = lstOrdSt.filterNot(_.storeId == fSt.storeId)
            lstOrdSt = lstOrdSt.+:(sOrdSt)
            ordAllStMap += ord.orderNo -> lstOrdSt
            newDist = newDist - distQty
      }
    }
    }
  }
  /*
* This method is used distribute store quantity push or pull.
*/
  //!!!!!!!! Test Finished... 

  def doDistToStore(dc: CalcDistributionEntity, st: CalcStoreEntity,ords4NewToOld:Boolean = false,tourlist:ListBuffer[Boolean]=null,tourmap:Map[Int,(Int,Int,Int,Int)]=null,isBoxArtCal:Boolean = false,isZeroMoq:Boolean=false): CalcDistributionEntity = {
    var dcEntity = dc
    var lstStores = dc.storeInfo.get
    var lstOrders = {
     if (dc.ordInfo != None && ords4NewToOld)
        dc.ordInfo.get.sortWith((a, b) => a.deliveryDate.after(b.deliveryDate) == true)
      else if (dc.ordInfo != None)
        dc.ordInfo.get.sortWith((a, b) => a.deliveryDate.before(b.deliveryDate) == true)
      else
        List[CalcOrderEntity]()
    }
    val tempOrders = lstOrders
    var ordStMap = dc.ordStMap
    val moq = dc.moq
    val moqFlag = dc.moqFlag
    var fSt = st
    val oldDist = getPrevDistToSt(fSt.storeId, ordStMap)
    var newDist = (if(!isBoxArtCal && !isZeroMoq) getRounded2MOQ(fSt.dist, moq, moqFlag) else fSt.dist) - oldDist
    if(isZeroMoq) { newDist = getTwoDicimal1(newDist)}
    val issplit = if(tourlist!=null && tourlist(0)) true else false
    var sptMap: Map[Int, Float] = Map()
    if(issplit && tourmap !=null && tourmap.get(st.storeId)!=None) {
      clearSplitDists(lstOrders, ordStMap, fSt)
       if(st.wish==0) tourmap.get(st.storeId).map(f => {

            if (!tourlist(1) && f._1 == 1) sptMap = sptMap + (1 -> (st.dist1))
            if (!tourlist(2) && f._2 == 1) sptMap = sptMap + (2 -> (st.dist2))
            if (!tourlist(3) && f._3 == 1) sptMap = sptMap + (3 -> (st.dist3))
            if (!tourlist(4) && f._4 == 1) sptMap = sptMap + (4 -> (st.dist4))
          })
      
      if(sptMap.size>0 || st.wish>0)newDist = oldDist +newDist   else newDist=0
    }
    if (newDist >= 0) {
      //push quantity
      breakable {
        for (ord <- tempOrders) {
          if (ord.remStock >= 0 && !(ord.remStock < moq && (moqFlag || st.dist == 0))) {
            if (newDist == 0)  break 
            var distQty = if (newDist >= ord.remStock) ord.remStock else newDist
            //QC 30422 Should not distribute more than the available stock.
            distQty = if(!isBoxArtCal && !isZeroMoq) getCeiled2MOQ(distQty, moq, moqFlag) else distQty
            var emptyStBase = CalcStoreBaseEntity(fSt.storeId, 0, 0, 0, 0)
            var lstOrdSt = ordStMap.get(ord.orderNo).getOrElse(List(emptyStBase))
            var sOrdSt = {
              val fStBase = lstOrdSt.filter(_.storeId == fSt.storeId)
              if (fStBase.size > 0) fStBase.head else emptyStBase
            }
            var sOrd = lstOrders.filter(_.orderNo == ord.orderNo).head
             if(isZeroMoq)
            {
                          fSt = doDistToSplits(fSt, sOrdSt, 0.01f, moqFlag, distQty,tourlist,tourmap,isStore=true,isBoxArtCal=isBoxArtCal,isZeroMoq=isZeroMoq)

            }else{
                          fSt = doDistToSplits(fSt, sOrdSt, moq, moqFlag, distQty,tourlist,tourmap,isStore=true,isBoxArtCal=isBoxArtCal,isZeroMoq=isZeroMoq)

            }
            fSt.dist = fSt.dist1 + fSt.dist2 + fSt.dist3 + fSt.dist4
            if(isZeroMoq){
              sOrd.assignedStock = getTwoDicimal1(sOrd.assignedStock + distQty)
            sOrd.remStock = getTwoDicimal1(sOrd.remStock - distQty)
            }else{
            sOrd.assignedStock = getOneDicimal(sOrd.assignedStock + distQty)
            sOrd.remStock = getOneDicimal(sOrd.remStock - distQty)}
            //            lstOrders.remove(_.orderNo == ord.orderNo)
            //            lstOrders.+:(sOrd)
            //IM20757505 in case of push the new entries are not being added, so the distribution is lost
            lstOrdSt = lstOrdSt.filterNot(_.storeId == fSt.storeId)
            lstOrdSt = lstOrdSt.+:(sOrdSt)
            ordStMap += ord.orderNo -> lstOrdSt
            newDist = newDist - distQty
            if (newDist == 0&&issplit) check4pushQtyInExcludedStores(fSt,sOrdSt,tempOrders,ordStMap,moq,moqFlag,tourlist,tourmap)
          }
        }
      }
    } else if (newDist < 0) {
      var removeQty = oldDist - (if(isZeroMoq)fSt.dist else getRounded2MOQ(fSt.dist, moq, moqFlag))
      var remQty = removeQty
      //pull distribution
      if (remQty > 0) {
        breakable {
          for (ord <- lstOrders.reverse) {
            if (ord.assignedStock > 0) {
              if (removeQty == 0) break
              var order = ord
              var singleOrdSt = ordStMap.get(ord.orderNo).getOrElse(List())
              var lstStBase = singleOrdSt.filter(_.storeId == fSt.storeId)
              if (singleOrdSt.size > 0 && lstStBase.size > 0) {
                var stBase = lstStBase.head
                var qDTS = stBase.dist1 + stBase.dist2 + stBase.dist3 + stBase.dist4
                if (removeQty >= qDTS) {
                  fSt.dist1 = fSt.dist1 - stBase.dist1
                  fSt.dist2 = fSt.dist2 - stBase.dist2
                  fSt.dist3 = fSt.dist3 - stBase.dist3
                  fSt.dist4 = fSt.dist4 - stBase.dist4
                  stBase.dist1 = 0
                  stBase.dist2 = 0
                  stBase.dist3 = 0
                  stBase.dist4 = 0
                  removeQty = removeQty - qDTS
                } else {
                  if (stBase.dist4 >= removeQty) {
                    stBase.dist4 = stBase.dist4 - removeQty
                    fSt.dist4 = fSt.dist4 - removeQty//stBase.dist4
                    removeQty = 0
                  } else {
                    removeQty = removeQty - stBase.dist4
                    fSt.dist4 = fSt.dist4 - stBase.dist4
                    stBase.dist4 = 0
                    if (stBase.dist3 >= removeQty) {
                      stBase.dist3 = stBase.dist3 - removeQty
                      fSt.dist3 = fSt.dist3 - removeQty//stBase.dist3
                      removeQty = 0
                    } else {
                      removeQty = removeQty - stBase.dist3
                      fSt.dist3 = fSt.dist3 - stBase.dist3
                      stBase.dist3 = 0
                      if (stBase.dist2 >= removeQty) {
                        stBase.dist2 = stBase.dist2 - removeQty
                        fSt.dist2 = fSt.dist2 - removeQty//stBase.dist2
                        removeQty = 0
                      } else {
                        removeQty = removeQty - stBase.dist2
                        fSt.dist2 = fSt.dist2 - stBase.dist2
                        stBase.dist2 = 0
                        if (stBase.dist1 >= removeQty) {
                          stBase.dist1 = stBase.dist1 - removeQty
                          fSt.dist1 = fSt.dist1 - removeQty
                          removeQty = 0
                        } else {
                          removeQty = removeQty - stBase.dist1
                          fSt.dist1 = fSt.dist1 - stBase.dist1
                          stBase.dist1 = 0
                        }
                      }
                    }
                  }
                }
                fSt.dist = fSt.dist1 + fSt.dist2 + fSt.dist3 + fSt.dist4
                //              singleOrdSt.remove(_.storeId == fSt.storeId)
                //              singleOrdSt.+:(stBase)
                ordStMap += ord.orderNo -> singleOrdSt
                order.assignedStock = order.assignedStock - (remQty - removeQty)
                order.remStock = order.remStock + (remQty - removeQty)
                remQty = removeQty
                //              lstOrders.remove(_.orderNo == ord.orderNo)
                //              lstOrders.+:(order)
              }
            }
          }
        }
      }
    }
    //    lstStores.remove(_.storeId == fSt.storeId)
    //    lstStores.+:(fSt)
    //    dcEntity.distQty = lstStores.foldLeft(0f)(_+_.dist)
    //    dcEntity.remQty = lstOrders.foldLeft(0f)(_+_.remStock)
    dcEntity.distQty = getDistForDC(ordStMap,isZeroMoq=isZeroMoq)
    dcEntity.remQty = lstOrders.foldLeft(0f)(_ + _.remStock) //cbDistEntity.remQty - tmpNewDistDC    
    dcEntity.storeInfo = Option(lstStores)
    dcEntity.ordInfo = Option(lstOrders)
    dcEntity.ordStMap = ordStMap
    dcEntity
  }

  def getExcludedSplitsWithLessDist(st: CalcStoreEntity, tourlist: ListBuffer[Boolean] = null, tourmap: Map[Int, (Int, Int, Int, Int)] = null) = {
    var stEntity = st
    var sptMap: Map[Int, Float] = Map()

    var excludetours4push: (Boolean, Boolean, Boolean, Boolean) = (false, false, false, false)
    if (tourlist != null  && tourlist(0) && tourmap != null && tourmap.get(st.storeId) != None) {
      excludetours4push = (tourlist(1), tourlist(2), tourlist(3), tourlist(4))
      tourmap.get(st.storeId).map(f => {

        if (excludetours4push._1 && f._1 == 1 && stEntity.split1 > 0 && stEntity.split1 - stEntity.dist1 > 0) sptMap = sptMap + (1 -> (stEntity.split1))
        if (excludetours4push._2 && f._2 == 1 && stEntity.split2 > 0 && stEntity.split2 - stEntity.dist2 > 0) sptMap = sptMap + (2 -> (stEntity.split2))
        if (excludetours4push._3 && f._3 == 1 && stEntity.split3 > 0 && stEntity.split3 - stEntity.dist3 > 0) sptMap = sptMap + (3 -> (stEntity.split3))
        if (excludetours4push._4 && f._4 == 1 && stEntity.split4 > 0 && stEntity.split4 - stEntity.dist4 > 0) sptMap = sptMap + (4 -> (stEntity.split4))

      })
    }
    sptMap
  }

  def getSptWithLessDist(st: CalcStoreEntity, tourlist: ListBuffer[Boolean] = null, tourmap: Map[Int, (Int, Int, Int, Int)] = null) = {

    var stEntity = st
    var sptMap: Map[Int, Float] = Map()

    if (tourlist != null &&tourlist(0) && tourmap != null && tourmap.get(st.storeId) != None) {
      tourmap.get(st.storeId).map(f => {

        if (f._1 == 1 && stEntity.split1 > 0 && stEntity.dist1 < stEntity.split1) sptMap = sptMap + (1 -> (stEntity.split1))
        if (f._2 == 1 && stEntity.split2 > 0 && stEntity.dist2 < stEntity.split2) sptMap = sptMap + (2 -> (stEntity.split2))
        if (f._3 == 1 && stEntity.split3 > 0 && stEntity.dist3 < stEntity.split3) sptMap = sptMap + (3 -> (stEntity.split3))
        if (f._4 == 1 && stEntity.split4 > 0 && stEntity.dist4 < stEntity.split4) sptMap = sptMap + (4 -> (stEntity.split4))

      })

    }
    if (sptMap.isEmpty) if (stEntity.split1 > 0 && stEntity.dist1 < stEntity.split1) sptMap = sptMap + (1 -> (stEntity.split1))
    sptMap

  }
  /*
   * This method is used to distribute the given quantity to all the splits  
   */
  // This method is used to used to compute for one single order
  // !!!!!!!!!!!!!!!!Test finished
  def doDistToSplits(st: CalcStoreEntity, stBase: CalcStoreBaseEntity, moq: Float, moqFlag: Boolean, qty: Float, tourlist: ListBuffer[Boolean] = null, tourmap: Map[Int, (Int, Int, Int, Int)] = null, sptMapParam: Map[Int, Float] = null, recal: Boolean = false, isStore: Boolean = false,isBoxArtCal:Boolean =false,isZeroMoq:Boolean=false): CalcStoreEntity = {
    var stEntity = st
    var stBaseEntity = stBase

    var tDist = if(!isBoxArtCal&& !isZeroMoq) getRounded2MOQ(qty, moq, moqFlag) else qty
    var sptMap: Map[Int, Float] = Map()
    var tSptQty = 0f
    var excludetours4push: (Boolean, Boolean, Boolean, Boolean) = (false, false, false, false)
    if (tDist > 0) {
      if (st.wish == 0 || (stEntity.split1 == 0 && stEntity.split2 == 0 && stEntity.split3 == 0 && stEntity.split4 == 0)) {
        if (tourlist != null && tourlist(0) && tourmap != null && tourmap.get(st.storeId) != None) {
          excludetours4push = (tourlist(1), tourlist(2), tourlist(3), tourlist(4))
          tourmap.get(st.storeId).map(f => {

            if (!excludetours4push._1 && f._1 == 1) sptMap = sptMap + (1 -> (stEntity.dist1))
            if (!excludetours4push._2 && f._2 == 1) sptMap = sptMap + (2 -> (stEntity.dist2))
            if (!excludetours4push._3 && f._3 == 1) sptMap = sptMap + (3 -> (stEntity.dist3))
            if (!excludetours4push._4 && f._4 == 1) sptMap = sptMap + (4 -> (stEntity.dist4))
            tSptQty = sptMap.size
          })
        } else {
          stBaseEntity.dist1 = stBaseEntity.dist1 + tDist
          stEntity.dist1 = stEntity.dist1 + tDist
          tDist = 0
        }
      } else {
        sptMap = Map(1 -> stEntity.split1, 2 -> stEntity.split2, 3 -> stEntity.split3, 4 -> stEntity.split4).filter(_._2 > 0)
        tSptQty = sptMap.foldLeft(0f)((a, b) => a + b._2)
      }
      if (sptMapParam != null) {
        sptMap = sptMap.filterNot(p => sptMapParam.contains(p._1))
        tSptQty = sptMap.foldLeft(0f)((a, b) => a + b._2)
      }
      if (recal) {
        val lesssptMap = getSptWithLessDist(st, tourlist, tourmap)
        if (lesssptMap.nonEmpty) {
          sptMap = lesssptMap
          tSptQty = sptMap.foldLeft(0f)((a, b) => a + b._2)
        }
      }
      val exsptMap: Map[Int, Float] = getExcludedSplitsWithLessDist(st, tourlist, tourmap)

      if (exsptMap.nonEmpty) {
        sptMap = exsptMap
        tSptQty = sptMap.foldLeft(0f)((a, b) => a + b._2)
      }

      //make on MOQ distribution util.Random.shuffle(sptMap)
      val lstMap = if (st.wish > 0) ListMap(sptMap.toSeq.sortBy(_._2).reverse: _*) else ListMap(sptMap.toSeq.sortBy(_._2): _*)
      //      println(st+" -- "+lstMap)

      for (a <- lstMap if (tDist > 0)) {
        a._1 match {
          case 1 => {
            if ((stEntity.dist1 == 0 && tDist - moq >= 0) || recal) {
              var temp = if (exsptMap.get(a._1).nonEmpty && tDist <= a._2) tDist else moq
              stBaseEntity.dist1 = stBaseEntity.dist1 + temp
              stEntity.dist1 = stEntity.dist1 + temp
              tDist = tDist - temp
            }
          }
          case 2 => {
            if ((stEntity.dist2 == 0 && tDist - moq >= 0) || recal) {
              var temp = if (exsptMap.get(a._1).nonEmpty && tDist <= a._2) tDist else moq
              stBaseEntity.dist2 = stBaseEntity.dist2 + temp
              stEntity.dist2 = stEntity.dist2 + temp
              tDist = tDist - temp
            }
          }
          case 3 => {
            if ((stEntity.dist3 == 0 && tDist - moq >= 0) || recal) {
              var temp = if (exsptMap.get(a._1).nonEmpty && tDist <= a._2) tDist else moq
              stBaseEntity.dist3 = stBaseEntity.dist3 + temp
              stEntity.dist3 = stEntity.dist3 + temp
              tDist = tDist - temp
            }
          }
          case 4 => {
            if ((stEntity.dist4 == 0 && tDist - moq >= 0) || recal) {
              var temp = if (exsptMap.get(a._1).nonEmpty && tDist <= a._2) tDist else moq
              stBaseEntity.dist4 = stBaseEntity.dist4 + temp
              stEntity.dist4 = stEntity.dist4 + temp
              tDist = tDist - temp
            }
          }
        }
      }

      //make factor distribution 

      var rQty = tDist
      for (a <- ListMap(sptMap.toSeq.sortBy(_._2): _*) if (tDist > 0)) {
        val stpF = if (st.wish == 0) 100 / tSptQty else (a._2 / tSptQty) * 100

        var fStk = (tDist * stpF / 100)
        if(!isZeroMoq){
          fStk = getCeiled2MOQ(fStk, moq, moqFlag)
        }
        if (fStk < moq && stEntity.dist < moq) fStk = moq
        fStk = checkQty(tDist, fStk, moq, moqFlag)
        val stTotalWish = st.split1 + st.split2 + st.split3 + st.split4
        val stTotalDist = (st.dist1 + st.dist2 + st.dist3 + st.dist4)

        a._1 match {
          case 1 => {

               if (fStk + st.dist1 > st.split1 && stTotalDist < stTotalWish)
               {   
                 if(isZeroMoq){
                  fStk = getTwoDicimal1(fStk - (fStk + st.dist1 - st.split1))}
                 else{
                   fStk = getTwoDicimal1(fStk - (fStk + st.dist1 - st.split1))
                 }
              } 
               rQty = rQty - fStk
            stBaseEntity.dist1 = stBaseEntity.dist1 + fStk
            stEntity.dist1 = stEntity.dist1 + fStk
          }
          case 2 => {

            if (fStk + st.dist2 > st.split2 && stTotalDist < stTotalWish) fStk = fStk - (fStk + st.dist2 - st.split2)
            rQty = rQty - fStk
            stBaseEntity.dist2 = stBaseEntity.dist2 + fStk
            stEntity.dist2 = stEntity.dist2 + fStk
          }
          case 3 => {

            if (fStk + st.dist3 > st.split3 && stTotalDist < stTotalWish) fStk = fStk - (fStk + st.dist3 - st.split3)
            rQty = rQty - fStk
            stBaseEntity.dist3 = stBaseEntity.dist3 + fStk
            stEntity.dist3 = stEntity.dist3 + fStk
          }
          case 4 => {

            if (fStk + st.dist4 > st.split4 && stTotalDist < stTotalWish) fStk = fStk - (fStk + st.dist4 - st.split4)
            rQty = rQty - fStk
            stBaseEntity.dist4 = stBaseEntity.dist4 + fStk
            stEntity.dist4 = stEntity.dist4 + fStk
          }
        }
      }
      if (rQty > 0) 
        if(isZeroMoq){
           doDistToSplits(stEntity, stBaseEntity, 0.01f, moqFlag, rQty, tourlist, tourmap, sptMapParam, true,isZeroMoq=isZeroMoq)
        }else{
        doDistToSplits(stEntity, stBaseEntity, moq, moqFlag, rQty, tourlist, tourmap, sptMapParam, true,isZeroMoq)}
    }
    
    stEntity
  }

  /*
     * This method is used to check the quantity match with remaining quantity
     */
   def checkQty(remQty: Float, qty: Float, moq: Float, moqFlag: Boolean) = {
    var result = qty
    val maxAllowedNegitavieQty = UFMUtils.maxAllowedQtyBasedOnPerc(moq, moqFlag, reqPerc)
    val remQtyr=UFMUtils.roundQtyToMoqBasedonPerc(remQty, moq, moqFlag, reqPerc)
    
    val moqQty = if (moqFlag) moq else 1f
    val diff={
      if (remQtyr - qty < 0) {
        // STAS AUTOEXP fix
        if (remQtyr - moqQty > 0){
          
           result = getRounded2MOQ(remQtyr,moqQty,moqFlag)
          if(result > remQty) result = getCeiled2MOQ(remQtyr,moqQty,moqFlag)
          } 
        else result = 0f
      }
    }
        result
  }


  /*
   * This method is used to get possible distribution w.r.t MOQ and factor  
   */
  //!!!!!!!!Test Finished
  def getPossibleDist(wish: Float, dist: Float, moq: Float, moqFlag: Boolean,isZeroMoq:Boolean = false): Float = {
    var tDist = dist
    if(!isZeroMoq){
     tDist = getRounded2MOQ(dist, moq, moqFlag)}
    //    moqFlag match {
    //      case true => {
    //        if ((wish == 0 && tDist - moq >= 0) || (wish > 0)) {
    //          val rem = getOneDicimal(dist % moq)
    //          if(rem != 0) tDist = tDist - rem + moq
    ////          tDist = round(dist / moq).toFloat * moq
    //        }
    //      }
    //      case false => {
    //        if ((wish == 0 && tDist - moq >= 0) || (wish > 0)) {
    //          val rem = getOneDicimal(dist % 1f)
    //          if(rem != 0) tDist = tDist - rem + 1f          
    ////          tDist = round(dist).toFloat
    //        }
    //      }
    //    }
    tDist
  }

  def getRounded2MOQ(dist: Float, moq: Float, moqFlag: Boolean) = {
    var tDist = dist
    if (moqFlag) {
      val rem = getOneDicimal(dist % moq)
      if (rem != 0) tDist = getOneDicimal(tDist - rem + moq)
    } else {
      val rem = getOneDicimal(dist % 1f)
      if (rem != 0) tDist = getOneDicimal(tDist - rem + 1f)
    }
    tDist
  }

  def getCeiled2MOQ(dist: Float, moq: Float, moqFlag: Boolean) = {
    var tDist = dist
    var rem = 0f
    if (moqFlag) {
      rem = getOneDicimal((dist - moq) % moq)
    } else {
      rem = getOneDicimal((dist - 1f) % 1f)
    }
    tDist = { if (rem >= 0) getOneDicimal(tDist - rem) else 0f }
    tDist
  }

  def getOneDicimal(value: Float) = {
    Round(value, 1)
    //    round(value*10).toFloat / 10
  }
def getTwoDicimal(value: Float) = {
    (Math.floor(value * 10000) / 10000).toFloat;
     //  round(value*10).toFloat / 10
  }
 def getTwoDicimal1(value: Float) = {
    //(Math.floor(value * 10) / 10).toFloat;
       round(value*100).toFloat / 100
  }
  def getTwoDicimal2(value: Float) = {
    //(Math.floor(value * 10) / 10).toFloat;
       round(value*10).toFloat / 10
  }

  /*
* This method is used to return rounded quantity
*/
  //!!!!!!!!!!!Test Finished
  def getRoundedQty(fact: Float, qty: Float, moq: Float, moqFlag: Boolean): Float = {
    var rQty = round(fact * qty).toFloat
    if (moqFlag) rQty = round(rQty / moq).toFloat * moq
    rQty
  }
  /*
* This method is used give the orders w.r.t the store from given order reference map.
* When map is filtered for a store it might return empty lists also
*/
  //!!!!!!!!!!!Test Finished  
  private def getOrdersDistToSt(stId: Int, ordStMap: Map[Long, List[CalcStoreBaseEntity]]) = {
    ordStMap.mapValues(_.filter(_.storeId == stId)).filter(_._2.size > 0).mapValues(_.head)
  }

  /*
* This method is used to return the previous distribution of the given store from 
 * order store reference map given and uses method getOrdersDistToSt
*/
  //!!!!!!!!!!!!Test Finished
  private def getPrevDistToSt(stId: Int, ordStMap: Map[Long, List[CalcStoreBaseEntity]]) = {
    getOrdersDistToSt(stId, ordStMap).mapValues(a => a.dist1 + a.dist2 + a.dist3 + a.dist4).foldLeft(0f)(_ + _._2)
  }
  /*
* This method is used to update the remaining stock in orders  
 */
  //Changed for IM 20728170
  private def calcRemStock(lstOrd: List[CalcOrderEntity], moq:Float,moqFlag:Boolean,isZeroMoq:Boolean = false) = {
    var lstOrders = lstOrd
    var rStk = 0f
    lstOrd.foreach(order => {
      order.physicalStock.isNaN() match {
        case true => if(isZeroMoq){rStk = getTwoDicimal1(order.orderedStock - order.assignedStock)}else{rStk = getOneDicimal(order.orderedStock - order.assignedStock)}
        case _ => if(isZeroMoq){ rStk = getTwoDicimal1(order.physicalStock - order.assignedStock)}else{rStk = getOneDicimal(order.physicalStock - order.assignedStock)}
      }
      order.remStock = UFMUtils.roundQtyToMoqBasedonPerc(rStk, moq, moqFlag, reqPerc)
      if(order.remStock < 0 && reqPerc > 0 ) order.remStock = 0
    })
    lstOrders
  }
  def Round(value: Float, decimal: Int) = {
    val p = pow(10, decimal).toFloat
    val result = round(value * p) / p
    result
  }

}
