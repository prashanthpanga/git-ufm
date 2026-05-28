package net.metrosystems.ufm.ordermaintenance.stocdist

import scala.annotation.serializable
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDStoreEntity
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.ordermaintenance.stocdist.entity.OMSDCalcBaseEntity
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.web.RootAppConstants
import scala.math.{ abs, pow, round }

@serializable
object OMSDCalcRoutine {
  def printStores(stLi: ListBuffer[OMSDStoreEntity], info:String = "") = {
    log.info("-------------------------------- " + info + " --------------------------------")
    stLi.foreach(a => {
      log.info(a.sid + "\t" + a.distQty + "\t" + "("+ a.distQty1 + "\t" + a.distQty2 + "\t" + a.distQty3 + "\t" + a.distQty4 + ")")
    })
  }
}//end of OMSDCalcRoutine object

@serializable
class OMSDCalcRoutine {

  /**
   * To run the article calculation.
   */
  def doCalcForArticle(calcBaseEnty: OMSDCalcBaseEntity,isBoxArtCal:Boolean=false,isBoxArtCalforMoq:Boolean=false): OMSDCalcBaseEntity = {
    if(calcBaseEnty.isPushDist()) doPushDist(calcBaseEnty,isboxartcheck=isBoxArtCal,isboxartcheckforMoq=isBoxArtCalforMoq)
    else if(calcBaseEnty.isPullDist()) doPullDist(calcBaseEnty,isboxartcheck=isBoxArtCal,isboxartcheckforMoq=isBoxArtCalforMoq)
    calcBaseEnty
  }//end of doCalcForArticle
  
  def doPushDist(calcBaseEnty:OMSDCalcBaseEntity, isboxartcheck:Boolean = false,isboxartcheckforMoq:Boolean = false): OMSDCalcBaseEntity = {
    var changedQty = calcBaseEnty.changedQty
    var shareQty   = calcBaseEnty.shareQty
    while (changedQty > 0) {
       if(isboxartcheckforMoq){
                 if(calcBaseEnty.currDistQty >0 && calcBaseEnty.currDistQty < 0.1){shareQty=0.01f}
                 else{shareQty=0.1f}
               }
      (calcBaseEnty.isDistributionKey, calcBaseEnty.isPreferredSt) match {
        case (true, false) | (true, true) =>
          pushDistributionKey(calcBaseEnty, calcBaseEnty.isPreferredSt); changedQty = 0
        case (false, true) => {
          var stL = calcBaseEnty.stLi.filter(_.distQty == 0)
          if (!stL.isEmpty && stL.size > 0) {
            stL.sortBy(_.BC).foreach(st => {
              if (changedQty > 0) {
                st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
                changedQty = (changedQty - shareQty)
              }
            })
          } else {
            calcBaseEnty.stLi.sortWith((a, b) => a.distQty < b.distQty).sortBy { _.BC } foreach (st => {
              if (changedQty > 0) {
                st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
                changedQty = (changedQty - shareQty)
              }
            })
          }

        }
        case (false, false) => {
          calcBaseEnty.stLi.sortBy(_.distQty).foreach(st => {
            if (changedQty > 0) {
              if(isboxartcheckforMoq && changedQty < shareQty ){
                st.distQty_=(st.distQty + changedQty); st.setChangeType(StateChangeType.UPDATE)
                changedQty = (changedQty - changedQty)
              }
              else if((isboxartcheck && changedQty < shareQty))
              {
                st.distQty_=(st.distQty + changedQty); st.setChangeType(StateChangeType.UPDATE)
              changedQty = (changedQty - changedQty)
              }else {
              st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
              changedQty = (changedQty - shareQty)
              }
            }
          })
        }

        case _ => //
      }
      
      /*if (calcBaseEnty.isPreferredSt) {
        var stL = calcBaseEnty.stLi.filter(_.distQty == 0)
        if (!stL.isEmpty && stL.size > 0) {
          stL.sortBy(_.BC).foreach(st => {
            if (changedQty > 0) {
              st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
              changedQty = (changedQty - shareQty)
            }
          })
        } else {
          calcBaseEnty.stLi.sortWith((a, b) => a.distQty < b.distQty).sortBy { _.BC }foreach(st => {
            if (changedQty > 0) {
              st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
              changedQty = (changedQty - shareQty)
            }
          })
        }
      } else {
      calcBaseEnty.stLi.sortBy(_.distQty).foreach(st => {
        if (changedQty > 0) {
          st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
          changedQty = (changedQty - shareQty)
        }
      })
      }*/
    } //end of while

    calcBaseEnty
  }//end of doCalcForArticle
  
  def doPullDist(calcBaseEnty: OMSDCalcBaseEntity,isboxartcheck:Boolean = false,isboxartcheckforMoq:Boolean = false): OMSDCalcBaseEntity = {
    var changedQty = calcBaseEnty.changedQty
    var shareQty   = calcBaseEnty.shareQty
    if(isboxartcheckforMoq){
                 if(calcBaseEnty.currDistQty < 0.1){shareQty=0.01f}
                 else{shareQty=0.1f}
                
     }
    while (changedQty > 0) {
      calcBaseEnty.stLi.filter(_.distQty > 0).sortWith((a, b) => (a.distQty > b.distQty)).foreach(st => {
        if (changedQty > 0) {
         /* if(isboxartcheck && calcBaseEnty.currDistQty==0){
            shareQty=0.1f
            st.distQty_=(gettwoDicimal((st.distQty - st.distQty))); st.setChangeType(StateChangeType.UPDATE)
            println("Changed qty for zeroooooo " +changedQty + "store id " + st.sid + " store dist" + st.distQty)
            changedQty = gettwoDicimal(changedQty - shareQty)
          }*/
          if(isboxartcheckforMoq && calcBaseEnty.currDistQty==0){
            if(st.distQty<0.1){shareQty=0.01f}else {shareQty=0.1f}
            st.distQty_=(gettwoDicimal((st.distQty - st.distQty))); st.setChangeType(StateChangeType.UPDATE)
            println("Changed qty for zeroooooo " +changedQty + "store id " + st.sid + " store dist" + st.distQty)
            changedQty = gettwoDicimal(changedQty - shareQty)
          }
          else if(isboxartcheckforMoq && (changedQty < shareQty)){
          st.distQty_=(gettwoDicimal((st.distQty - changedQty))); st.setChangeType(StateChangeType.UPDATE)
          println("Changed qty for less than zero " +changedQty + "store id " + st.sid + " store dist" + st.distQty)
          changedQty = gettwoDicimal(changedQty - changedQty)
          } 
          else if((isboxartcheck && (changedQty < shareQty))){
          st.distQty_=(st.distQty - changedQty); st.setChangeType(StateChangeType.UPDATE)
          changedQty = (changedQty - changedQty)
          } 
        else{
          
          st.distQty_=(gettwoDicimal((st.distQty - shareQty))); st.setChangeType(StateChangeType.UPDATE)
          println("Changed qty " +changedQty + "store id " + st.sid + " store dist" + st.distQty)
          changedQty = gettwoDicimal(changedQty - shareQty)
        }
      }
      
      })
    } //end of while

    calcBaseEnty
  }//end of doCalcForArticle
  
  def gettwoDicimal(value: Float) = {
    Round(value, 2)
    //    round(value*10).toFloat / 10
  }
  
  def Round(value: Float, decimal: Int) = {
    val p = pow(10, decimal).toFloat
    val result = round(value * p) / p
    result
  }
  
 /*Push Qty for  distribution key*/ 
  def pushDistributionKey(calcBaseEnty: OMSDCalcBaseEntity, isPreferSt: Boolean = false) = {
    var changedQty = calcBaseEnty.changedQty
    var shareQty = calcBaseEnty.shareQty
    var temp = 0f
    val storesList = calcBaseEnty.stLi.filter(_.getStoreDistPercentage > 0f)
    val noOfStores = storesList.size
    val sumOfOneMOQQty = noOfStores * shareQty
    (changedQty <= sumOfOneMOQQty) match {
      case true => {
        (isPreferSt) match {
          case true => {
            storesList.sortBy(_.distQty).sortBy(_.BC).foreach(st => {
              if (changedQty > 0) {
                st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
                changedQty = (changedQty - shareQty)
              }
            })
          }
          case false => {
            storesList.sortBy(_.distQty).foreach(st => {
              if (changedQty > 0) {
                st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
                changedQty = (changedQty - shareQty)
              }
            })
          }
        }
      }
      case false => {
        (isPreferSt) match {
          case true => storesList.sortBy(_.distQty).sortBy(_.BC).foreach(st => {
            val qty = UFMUtils.Round(((st.getStoreDistPercentage) * (changedQty)) / (RootAppConstants.DECIMAL_PLACES_MULTIPLIER), 2)
            val rem = UFMUtils.Round(qty % shareQty, 2)
            val distQty = (rem > 0f) match {
              case true  => (qty - rem) + shareQty
              case false => (qty)
            }
            st.distQty_=(st.distQty + distQty)
            temp += distQty
            st.setChangeType(StateChangeType.UPDATE)
          })
          case false => storesList.sortBy(_.distQty).foreach(st => {
            val qty = UFMUtils.Round(((st.getStoreDistPercentage) * (changedQty)) / (RootAppConstants.DECIMAL_PLACES_MULTIPLIER), 2)
            val rem = UFMUtils.Round(qty % shareQty, 2)
            val distQty = (rem > 0f) match {
              case true  => (qty - rem) + shareQty
              case false => (qty)
            }
            st.distQty_=(st.distQty + distQty)
            temp += distQty
            st.setChangeType(StateChangeType.UPDATE)
          })
        }
        var deviation = (temp > changedQty) match {
          case true  => (temp - changedQty)
          case false => 0f
        }
        (deviation > 0f) match {
          case true => {
            while (deviation > 0) {
              calcBaseEnty.stLi.filter(_.getStoreDistPercentage > 0f).sortWith((a, b) => a.distQty > b.distQty).foreach(st => {
                (deviation > 0) match {
                  case true => {
                    st.distQty_=(st.distQty - shareQty)
                    deviation = deviation - shareQty
                    if (deviation == 0) changedQty = 0f
                  }
                  case false => changedQty = 0f
                }
              })
            }
          }
          case false => changedQty = 0f
        }
      }
    }

  }// end of pushDistributionKey
}//end of OMSDCalcRoutine