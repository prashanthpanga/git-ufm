package net.metrosystems.ro.transition.calc

import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.calc.CalcBaseEntity
import net.metrosystems.ufm.common.calc.CalcOrderEntity
import net.metrosystems.ufm.common.calc.CalcStoreEntity
import org.junit.Test
import net.metrosystems.ufm.common.calc.CalcRoutine
import net.metrosystems.ufm.common.calc.CalcDistributionEntity
import net.metrosystems.ufm.common.calc.CalcStoreBaseEntity
import java.text.SimpleDateFormat
import scala.collection.immutable.HashMap
import java.util.Date

import org.junit.Ignore
import org.scalatest.junit.JUnitSuite

class DistributionRoutineTest extends JUnitSuite  {
  var avg = ArtVarGeb(218685, 1, 1)
  val cr = new CalcRoutine()
  // var st3 = CalcStoreEntity(5099, false, 10, 0, 0, 0, 0, 10, 0, 0, 0, 0, 0, 39001, 52007279)
  // var st4 = CalcStoreEntity(5100, false, 20, 0, 0, 0, 0, 20, 0, 0, 0, 0, 0, 39001, 52007279)
  var dtFormat = new SimpleDateFormat("dd.mm.yyyy")

  var lstOrder56666 = List(
    CalcOrderEntity(52007279, dtFormat.parse("30.06.2013"), 400, 0, 400, 400, 43351, 0))
  //,CalcOrderEntity(52005826, dtFormat.parse("01.07.2013"), 600, 60, Float.NaN, 540, 43401, 56666,1) //    CalcOrderEntity(1003, dtFormat.parse("10.03.2012"), 300, 0, 60, 240, 1111, 42200)
  //)
  var lstOrder57777 = List(
    CalcOrderEntity(52007413, dtFormat.parse("30.06.2013"), 300, 0, 290, 0, 43401, 57777),
    CalcOrderEntity(52007355, dtFormat.parse("30.06.2013"), 300, 360, 410, 0, 43401, 57777) //    CalcOrderEntity(1003, dtFormat.parse("10.03.2012"), 300, 0, 60, 240, 1111, 42200)
    )

  var lstStores1 = List(
    CalcStoreEntity(5114, false, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 56666, 52007279),
    CalcStoreEntity(5134, false, 20, 19, 0, 0, 0, 20, 20, 0, 0, 0, 0, 56666, 52007279),
    CalcStoreEntity(5127, false, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 56666, 52007279),
    CalcStoreEntity(5129, false, 40, 40, 0, 0, 0, 50, 50, 0, 0, 0, 0, 56666, 52007279))

  var lstStores2 = List(
    CalcStoreEntity(5115, false, 100, 10, 0, 0, 0, 10, 10, 0, 0, 0, 0, 57777, 52007279),
    CalcStoreEntity(5117, false, 30, 10, 0, 0, 0, 10, 10, 0, 0, 0, 0, 57777, 52007279),
    CalcStoreEntity(5119, false, 20, 10, 0, 0, 0, 10, 10, 0, 0, 0, 0, 57777, 52007279))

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
  var stBE1 = List(
    CalcStoreBaseEntity(5115, 300, 0, 0, 0),
    CalcStoreBaseEntity(5117, 100, 0, 0, 0),
    CalcStoreBaseEntity(5119, 200, 0, 0, 0))

  var stBE2 = List(
    CalcStoreBaseEntity(5114, 0, 0, 0, 0),
    CalcStoreBaseEntity(5134, 20, 0, 0, 0),
    CalcStoreBaseEntity(5127, 0, 0, 0, 0),
    CalcStoreBaseEntity(5129, 50, 0, 0, 0))

  var stBE3 = List(
    CalcStoreBaseEntity(5115, 10, 0, 0, 0),
    CalcStoreBaseEntity(5117, 10, 0, 0, 0),
    CalcStoreBaseEntity(5119, 10, 0, 0, 0))

  var stBE4 = List(
    CalcStoreBaseEntity(5114, 0, 0, 0, 0),
    CalcStoreBaseEntity(5134, 0, 0, 0, 0),
    CalcStoreBaseEntity(5127, 0, 0, 0, 0),
    CalcStoreBaseEntity(5129, 0, 0, 0, 0))

  var stBE5 = List(
    CalcStoreBaseEntity(5115, 300, 0, 0, 0),
    CalcStoreBaseEntity(5117, 100, 0, 0, 0),
    CalcStoreBaseEntity(5119, 200, 0, 0, 0),
    CalcStoreBaseEntity(5114, 0, 0, 0, 0),
    CalcStoreBaseEntity(5134, 20, 0, 0, 0),
    CalcStoreBaseEntity(5127, 0, 0, 0, 0),
    CalcStoreBaseEntity(5129, 50, 0, 0, 0))

  var ordStMap1 = HashMap[Int, List[CalcStoreBaseEntity]]()
  ordStMap1 = HashMap(52007279 -> stBE1, 52007279 -> stBE2)
  var ordStMap2 = HashMap[Int, List[CalcStoreBaseEntity]]()
  ordStMap2 = HashMap(52007355 -> stBE3, 52007413 -> stBE4)
  var ordStMap3 = HashMap[Long, List[CalcStoreBaseEntity]]()
  ordStMap3 = HashMap(52007279l -> stBE5)

  //  ordStMap += 1003->stBE1003

  var dc56666 = CalcDistributionEntity(0, 56666, 10, true, 60, 70, 400, Option(lstOrder56666), Option(lstStores1), ordStMap3)
  var dc57777 = CalcDistributionEntity(0, 57777, 10, true, 150, 150, 400, Option(lstOrder56666), Option(lstStores2), ordStMap3)
  //  var dc42300 = CalcDistributionEntity(0, 42200, 10, true, 0, 0, 30, Option(lstOrder42200), Option(lstStores2), ordStMap2)
  var lstDC5xxxx = List(dc56666, dc57777) //dc57777,
  var cbBase = CalcBaseEntity(ArtVarGeb(218685, 1, 1), dtFormat.parse("04.07.2013"), 209, 400, 400, lstDC5xxxx, 43351, 52007279, true, 1)
  //    var dc42200 = CalcDistributionEntity(0, 42200, 10, true, 590, 0, 0,  Option(List()), Option(List()))    

  //  var dc42500 = CalcDistributionEntity(0, 42500, 5, true, 450, 0, 0, Option(List()), Option(List()))
  //  var lstDC42200 = List(
  //    dc42200, dc42300, dc42400, dc42500)
  //  var artDC = CalcBaseEntity(
  //    avg, dtFormat.parse("12.03.2012"), 2130, 888, 0, lstDC42200)

  //  var lstOrder42300 = List(
  //    CalcOrderEntity(1002, dtFormat.parse("21.01.2012"), 500, 80, 230, 0, 2222, 42300),
  //    CalcOrderEntity(1009, dtFormat.parse("10.02.2012"), 180, 40, 100, 0, 1111, 42300),
  //    CalcOrderEntity(1013, dtFormat.parse("01.03.2012"), 300, 0, 60, 0, 1111, 42300),
  //    CalcOrderEntity(1018, dtFormat.parse("10.03.2012"), 300, 0, 60, 0, 2222, 42300),
  //    CalcOrderEntity(1031, dtFormat.parse("15.03.2012"), 100, 0, 0, 0, 1111, 42300))

  //  var lstOrder56666 = List(
  //    CalcOrderEntity(1003, dtFormat.parse("25.02.2012"), 0, 1200, 450, 650, 1111, 42400),
  //    CalcOrderEntity(10030, dtFormat.parse("15.03.2012"), 800, 0, 0, 800, 2222, 42400))
  //
  //  var lstOrder57777 = List(
  //    CalcOrderEntity(1005, dtFormat.parse("01.03.2012"), 0, 450, 300, 150, 1111, 42500),
  //    CalcOrderEntity(1029, dtFormat.parse("15.03.2012"), 280, 0, 0, 280, 2222, 42500))

  /** To print the values, for testing */
  /* def printCalcEntity(cbe: CalcBaseEntity): Unit = {
		println("********************* CalcBaseEntity for ARTICLE:" + cbe.avg  + " ****************************")		
		println(" AVG:" + cbe.avg + "\t" + "\t" + cbe.wishQty + "\t" + cbe.distQty  + "\t" + cbe.remQty)				
		cbe.distEntity.foreach(dc => {						
			println("====================================================================================")
			println("  DC:" + dc.dcNr + "  INFO: " + dc.moq + "\t" + dc.moqFlag + "\t" + dc.wishQty + "\t" + dc.distQty  + "\t" + dc.remQty)
			dc.ordInfo.getOrElse(List()).foreach(ord =>  println("   ord: " +  ord.orderNo + "\t" + ord.deliveryDate + "\t" + ord.physicalStock + "\t" + ord.orderedStock + "\t" + ord.assignedStock  + "\t" + ord.remStock))
			dc.storeInfo.getOrElse(List()).foreach(st =>  println("   st: " +  st.storeId + "\t" + st.wish+ "\t" + st.dist + "\t" + st.dist1 + "\t" + st.dist2 + "\t" + st.dist3 + "\t" + st.dist4))
			for ((clcOrdId, lbCalcSpEnty) <- dc.ordStMap) {								
				lbCalcSpEnty.foreach(split => println(   "   sp:" + clcOrdId  + "\t" + split.storeId + "\t" + split.dist1 + "\t" + split.dist2 + "\t" + split.dist3 + "\t" + split.dist4))				
			}//end of ordSt map iteration.
		  var dcAssQty = dc.ordStMap.foldLeft(0f)((a, b) => a + b._2.foldLeft(0f)((c, d) => c + (d.dist1 + d.dist2 + d.dist3 + d.dist4)))
		  println(" DC:" + dc.dcNr + " assQty:" +  dcAssQty + " isCalcRequired:" + dc.isCalcRequired) 
		})		
	}//end of print operation.    
  */
  /** To print the values, for testing */
  def printCalcEntity(cbe: CalcBaseEntity): Unit = {
    println("********************* CalcBaseEntity for ARTICLE:" + cbe.avg + "For SA: " + cbe.isSACalc + "****************************")
    println(" AVG:" + cbe.avg + "\t" + "\t" + cbe.wishQty + "\t" + cbe.distQty + "\t" + cbe.remQty + "\t" + cbe.orderNo + "\t" + cbe.suppNr + "\t" + cbe.ordTyp)
    cbe.distEntity.foreach(dc => {
      println("=============================================================================================")
      println("  DC:" + dc.dcNr + "  INFO: " + dc.moq + "\t" + dc.moqFlag + "\t" + dc.wishQty + "\t" + dc.distQty + "\t" + dc.remQty)
      dc.ordInfo.getOrElse(List()).foreach(ord => println("Dc level ord: " + ord.orderNo + "\t" + ord.deliveryDate + "\t" + ord.orderedStock + "\t" + ord.physicalStock + "\t" + ord.assignedStock + "\t" + ord.remStock + "\t" + ord.dcNr))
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

  def printResults(st: CalcStoreEntity) = {
    println("St : " + st.storeId)
    println("Wish & Dist : " + st.wish + " " + st.dist)
    println("Wish1& Dist1 : " + st.split1 + " " + st.dist1)
    println("Wish2& Dist2 : " + st.split2 + " " + st.dist2)
    println("Wish3& Dist3 : " + st.split3 + " " + st.dist3)
    println("Wish3& Dist4 : " + st.split4 + " " + st.dist4)
  }

  def printArt(cbBase: CalcBaseEntity) = {
    println("Art Var Geb :" + cbBase.avg)
    println("Assigned, Rem Stock :" + cbBase.distQty + ", " + cbBase.remQty)
  }
  def printDC(cbDistBase: CalcDistributionEntity) = {
    println("Art Var Geb :" + cbDistBase.dcNr)
    println("Assigned, Rem Stock :" + cbDistBase.distQty + ", " + cbDistBase.remQty)
  }

  def printStores(lstSt: List[CalcStoreEntity]) = {
    lstSt.foreach(a => {
      println("St ID\tdist\tdist1\twish\tsplit1")
      println(a.storeId + "\t" + a.dist + "\t" + a.dist1 + "\t" + a.wish + "\t" + a.split1)
    })
  }

  def printOrders(lstOrd: List[CalcOrderEntity]) = {
    lstOrd.foreach(a => {
      println("Ord No\tDel Day\tord.stk\tass.stk\tGRE\tRem.stk")
      println(a.orderNo + "\t" + a.deliveryDate + "\t" + a.orderedStock + a.assignedStock + "\t" + a.physicalStock + "\t" + a.remStock)
    })
  }

  def printOrderStMap(oStMap: Map[Int, List[CalcStoreBaseEntity]]) = {
    println("Order => List of CalcBase")
    oStMap.toList.foreach(a => {
      println(a._1 + "=>" + a._2)
    })
  }

  def getTestData = {
    var baseEntity: CalcBaseEntity = null
    var avg = ArtVarGeb(1001, 1, 1)
    val lstOrder42200 = List(
      CalcOrderEntity(1001, dtFormat.parse("15.01.2012"), 0, 600, 230, 370, 1111, 42200),
      CalcOrderEntity(1010, dtFormat.parse("21.01.2012"), 0, 180, 0, 180, 2222, 42200),
      CalcOrderEntity(1023, dtFormat.parse("10.03.2012"), 300, 0, 60, 240, 1111, 42200),
      CalcOrderEntity(1028, dtFormat.parse("15.03.2012"), 100, 0, 0, 100, 2222, 42200))

    val lstOrder42300 = List(
      CalcOrderEntity(1002, dtFormat.parse("21.01.2012"), 500, 480, 230, 250, 2222, 42300),
      CalcOrderEntity(1009, dtFormat.parse("10.02.2012"), 0, 180, 0, 180, 1111, 42300),
      CalcOrderEntity(1013, dtFormat.parse("01.03.2012"), 300, 0, 60, 240, 1111, 42300),
      CalcOrderEntity(1018, dtFormat.parse("10.03.2012"), 300, 0, 60, 240, 2222, 42300),
      CalcOrderEntity(1031, dtFormat.parse("15.03.2012"), 100, 0, 0, 100, 1111, 42300))

    val lstOrder42400 = List(
      CalcOrderEntity(1003, dtFormat.parse("25.02.2012"), 0, 1200, 450, 650, 1111, 42400),
      CalcOrderEntity(10030, dtFormat.parse("15.03.2012"), 800, 0, 0, 800, 2222, 42400))
      
    val lstOrder42500 = List(
      CalcOrderEntity(1005, dtFormat.parse("01.03.2012"), 0, 450, 300, 150, 1111, 42500),
      CalcOrderEntity(1029, dtFormat.parse("15.03.2012"), 280, 0, 0, 280, 2222, 42500))

    val lstStores1 = List(
      CalcStoreEntity(101, false, 100, 80, 20, 0, 0, 0, 0, 0, 0, 0, 0, 42200),
      CalcStoreEntity(102, false, 60, 60, 0, 0, 0, 0, 0, 0, 0, 0, 0, 42200),
      CalcStoreEntity(103, false, 60, 40, 20, 0, 0, 0, 0, 0, 0, 0, 0, 42200),
      CalcStoreEntity(104, false, 40, 40, 0, 0, 0, 0, 0, 0, 0, 0, 0, 42200),
      CalcStoreEntity(105, false, 60, 40, 20, 0, 0, 0, 0, 0, 0, 0, 0, 42200),
      CalcStoreEntity(106, false, 20, 20, 0, 0, 0, 0, 0, 0, 0, 0, 0, 42200),
      CalcStoreEntity(107, false, 10, 10, 0, 0, 0, 0, 0, 0, 0, 0, 0, 42200))
    val lstStores2 = List(
      CalcStoreEntity(201, false, 270, 120, 80, 60, 10, 0, 0, 0, 0, 0, 0, 42300),
      CalcStoreEntity(202, false, 120, 90, 30, 0, 0, 0, 0, 0, 0, 0, 0, 42300),
      CalcStoreEntity(203, false, 100, 80, 20, 0, 0, 0, 0, 0, 0, 0, 0, 42300),
      CalcStoreEntity(204, false, 120, 80, 40, 0, 0, 0, 0, 0, 0, 0, 0, 42300),
      CalcStoreEntity(205, false, 100, 80, 20, 0, 0, 0, 0, 0, 0, 0, 0, 42300),
      CalcStoreEntity(206, false, 110, 80, 30, 0, 0, 0, 0, 0, 0, 0, 0, 42300),
      CalcStoreEntity(207, false, 80, 60, 20, 0, 0, 0, 0, 0, 0, 0, 0, 42300),
      CalcStoreEntity(208, false, 60, 40, 20, 0, 0, 0, 0, 0, 0, 0, 0, 42300),
      CalcStoreEntity(209, false, 50, 40, 10, 0, 0, 0, 0, 0, 0, 0, 0, 42300),
      CalcStoreEntity(210, false, 50, 40, 10, 0, 0, 0, 0, 0, 0, 0, 0, 42300),
      CalcStoreEntity(211, false, 40, 30, 10, 0, 0, 0, 0, 0, 0, 0, 0, 42300))
    val lstStores3 = List(
      CalcStoreEntity(301, false, 30, 22.5f, 7.5f, 0, 0, 0, 0, 0, 0, 0, 0, 42400),
      CalcStoreEntity(302, false, 11.5f, 11.5f, 0, 0, 0, 0, 0, 0, 0, 0, 0, 42400),
      CalcStoreEntity(303, false, 2.5f, 2.5f, 0, 0, 0, 0, 0, 0, 0, 0, 0, 42400),
      CalcStoreEntity(304, false, 2.5f, 2.5f, 0, 0, 0, 0, 0, 0, 0, 0, 0, 42400))
    val lstStores4 = List(
      CalcStoreEntity(401, false, 31, 31, 0, 0, 0, 0, 0, 0, 0, 0, 0, 42500),
      CalcStoreEntity(402, false, 26, 26, 0, 0, 0, 0, 0, 0, 0, 0, 0, 42500),
      CalcStoreEntity(403, false, 15, 15, 0, 0, 0, 0, 0, 0, 0, 0, 0, 42500))

    baseEntity
  }

  @Test
  @Ignore
  def testCalcRoutineWithSupplierAssignmentCalc() {
    printCalcEntity(cbBase)
    cr doCalcForArticle cbBase
    printCalcEntity(cbBase)

  }
  
  @Test
  @Ignore
  def testCalcRoutineWithStockAssignmentCalc() {
    cbBase.isSACalc=false
    printCalcEntity(cbBase)
    cr doCalcForArticle cbBase
    printCalcEntity(cbBase)

  }


}