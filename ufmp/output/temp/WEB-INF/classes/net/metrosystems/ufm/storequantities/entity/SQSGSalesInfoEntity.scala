package net.metrosystems.ufm.storequantities.entity

import net.metrosystems.ufm.common.calc.ArtVarGeb
import scala.collection.mutable.ListBuffer
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.DateUtil
@serializable
case class SQSGSalesInfoEntity() {
  var sgNr:Int = 0
  
  var salesHistoryList = HashMap[ArtVarGeb,ListBuffer[SQSalesInfoEntity] ]()
  var openOrdersList = Map[ArtVarGeb,ListBuffer[SQOpenOrderArticleEntity] ]()
   var moveHistoryEntity:SQMoveHistoryEntity=null
   
  
  def getSGSalesData(){
    val standradardSalesEntity =  SQSalesInfoEntity(620132,1,1,0,"STANDARD_SALES",1)
    val promoSalesEntity =  SQSalesInfoEntity(620132,1,1,0,"PROMOTION_SALES",2)
    val monSellOutEntity =  SQSalesInfoEntity(620132,1,1,0,"MON_SELL_OUT_SALES",3)
    val sellOutSalesEntity =  SQSalesInfoEntity(620132,1,1,0,"SELL_OUT_SALES",4)
    val depotTransferEntity =  SQSalesInfoEntity(620132,1,1,0,"DEPO_TRANSFER_SALES",5)
    /*
    val standradardSalesEntity1 =  SQSalesInfoEntity(620415,1,1,0,"STANDARD_SALES",1)
    val promoSalesEntity1 =  SQSalesInfoEntity(620415,1,1,0,"PROMOTION_SALES",2)
    val monSellOutEntity1 =  SQSalesInfoEntity(620415,1,1,0,"MON_SELL_OUT_SALES",3)
    val sellOutSalesEntity1 =  SQSalesInfoEntity(620415,1,1,0,"SELL_OUT_SALES",4)
    val depotTransferEntity1 =  SQSalesInfoEntity(620415,1,1,0,"DEPO_TRANSFER_SALES",5)
    val list = ListBuffer(standradardSalesEntity,promoSalesEntity,sellOutSalesEntity,monSellOutEntity,depotTransferEntity)
    
    val list1 = ListBuffer(standradardSalesEntity1,promoSalesEntity1,sellOutSalesEntity1,monSellOutEntity1,depotTransferEntity1)
       val standradardSalesEntity2 =  SQSalesInfoEntity(656505,1,1,0,"STANDARD_SALES",1)
    val promoSalesEntity2 =  SQSalesInfoEntity(656505,1,1,0,"PROMOTION_SALES",2)
    val monSellOutEntity2 =  SQSalesInfoEntity(656505,1,1,0,"MON_SELL_OUT_SALES",3)
    val sellOutSalesEntity2 =  SQSalesInfoEntity(656505,1,1,0,"SELL_OUT_SALES",4)
    val depotTransferEntity2 =  SQSalesInfoEntity(656505,1,1,0,"DEPO_TRANSFER_SALES",5)
    val list2 = ListBuffer(standradardSalesEntity2,promoSalesEntity2,sellOutSalesEntity2,monSellOutEntity2,depotTransferEntity2)
    val avg = ArtVarGeb(620132,1,1)
    val avg1 = ArtVarGeb(620415,1,1)
     val avg2 = ArtVarGeb(656505,1,1)
    salesHistoryList.+=( avg -> list)
    salesHistoryList.+=( avg1 -> list1)
    salesHistoryList.+=( avg2 -> list2)
    */
      /*val openOrdEntity1 = SQOpenOrderArticleEntity(1,620132,1,1,10, DateUtil.today,120, 1115,10000)
    val openOrdEntity2 = SQOpenOrderArticleEntity(1,620132,1,1,10, DateUtil.getNextDayDate(),150, 1115,10000)
    val openOrdEntity3 = SQOpenOrderArticleEntity(1,620132,1,1,10, DateUtil.getNextDayDate(DateUtil.getNextDayDate()),140, 1115,10001)
    val openOrdEntity4 = SQOpenOrderArticleEntity(1,620132,1,1,10, DateUtil.getNextDayDate(DateUtil.getNextDayDate()),140, 1115,10001)
    val openOrdEntity5 = SQOpenOrderArticleEntity(1,620415,1,1,10, DateUtil.getNextDayDate(DateUtil.getNextDayDate()),160, 1115,10001)
    val openOrdEntity6 = SQOpenOrderArticleEntity(1,620415,1,1,10, DateUtil.getNextDayDate(DateUtil.getNextDayDate()),170, 1115,10001)
    val openOrdEntity7 = SQOpenOrderArticleEntity(1,656505,1,1,10, DateUtil.getNextDayDate(DateUtil.getNextDayDate()),160, 1115,10001)
    val openOrdEntity8 = SQOpenOrderArticleEntity(1,656505,1,1,10, DateUtil.getNextDayDate(DateUtil.getNextDayDate()),170, 1115,10001)
    val openOrdlist = ListBuffer(openOrdEntity1,openOrdEntity2,openOrdEntity3,openOrdEntity4)
    val openOrdlist1 = ListBuffer(openOrdEntity5,openOrdEntity6)
        val openOrdlist2 = ListBuffer(openOrdEntity6,openOrdEntity7)
    
    openOrdersList.+=( avg -> openOrdlist)
    openOrdersList.+=( avg1 -> openOrdlist1)
    openOrdersList.+=( avg2 -> openOrdlist2)
 */   //moveHistoryEntity = SQMoveHistoryEntity(1,620132,1,1,(DateUtil.today,120),(DateUtil.today,120),(DateUtil.today,120),(DateUtil.today,120))
    
  }
}