package net.metrosystems.ufm.ordermaintenance.xdock

import scala.annotation.serializable
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDStoreEntity
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.ordermaintenance.xdock.entity.OMXDCalcBaseEntity
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.util._
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootAppConstants

@serializable
object OMXDCalcRoutine {
  def printStores(stLi: ListBuffer[OMXDStoreEntity], info:String = "") = {
    log.info("-------------------------------- " + info + " --------------------------------")
    stLi.foreach(a => {
      log.info(a.sid + "\t" + a.distQty + "\t" + "("+ a.distQty1 + "\t" + a.distQty2 + "\t" + a.distQty3 + "\t" + a.distQty4 + ")")
    })
  }
}//end of OMXDCalcRoutine object

@serializable
class OMXDCalcRoutine {

  /**
   * To run the article calculation.
   */
  def doCalcForArticle(calcBaseEnty: OMXDCalcBaseEntity, isBBXD: Boolean = false): OMXDCalcBaseEntity = {
    if(calcBaseEnty.isPushDist()) doPushDist(calcBaseEnty, isBBXD =isBBXD)
    else if(calcBaseEnty.isPullDist()) doPullDist(calcBaseEnty)
    calcBaseEnty
  }//end of doCalcForArticle
  
  def doPushDist(calcBaseEnty:OMXDCalcBaseEntity,isPreferredSt:Boolean=false, isBBXD: Boolean = false): OMXDCalcBaseEntity = {
    var changedQty = calcBaseEnty.changedQty
    var shareQty   = calcBaseEnty.shareQty
    while (changedQty > 0) {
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
          if (isBBXD) {
            val sumOfStoreWish = calcBaseEnty.stLi.filter(ele => ele.salesOrdNo != 0 && ele.orgDistQty > 0).foldLeft(0f)(_ + _.orgDistQty)
            if (changedQty > sumOfStoreWish) {
              calcBaseEnty.stLi.filter(ele => ele.salesOrdNo != 0 && ele.orgDistQty > 0).sortBy(_.distQty).foreach(st => {
                st.distQty_=(st.orgDistQty); st.setChangeType(StateChangeType.UPDATE)
                changedQty = (changedQty - st.orgDistQty)
              })
              calcBaseEnty.stLi.sortBy(_.distQty).foreach(st => {
                if (changedQty > 0) {
                  st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
                  changedQty = (changedQty - shareQty)
                }
              })
            } else calcBaseEnty.stLi.filter(ele => ele.salesOrdNo != 0 && ele.orgDistQty > 0).sortBy(_.distQty).foreach(st => {
              if (changedQty > 0) {
                st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
                changedQty = (changedQty - shareQty)
              }
            })
          } else
          calcBaseEnty.stLi.sortBy(_.distQty).foreach(st => {
            if (changedQty > 0) {
              st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
              changedQty = (changedQty - shareQty)
            }
          })
        }
        case _ => //
      }

      /* if (calcBaseEnty.isPreferredSt) {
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
      }else{      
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
  
  def doPullDist(calcBaseEnty: OMXDCalcBaseEntity): OMXDCalcBaseEntity = {
    var changedQty = calcBaseEnty.changedQty
    var shareQty   = calcBaseEnty.shareQty
    while (changedQty > 0) {
      calcBaseEnty.stLi.filter(_.distQty > 0).sortWith((a, b) => (a.distQty > b.distQty)).foreach(st => {
        if (changedQty > 0) {
          st.distQty_=(st.distQty - shareQty); st.setChangeType(StateChangeType.UPDATE)
          changedQty = (changedQty - shareQty)
        }
      })
    } //end of while

    calcBaseEnty
  } //end of doCalcForArticle
  
  /**
   * To run the article calculation.
   */
  def doCalcForStore(calcBaseEnty: OMXDCalcBaseEntity): OMXDCalcBaseEntity = {
    /* Note:- Commented bez, With this logic if all stores assigned to zero dist qty, if you click on calc button
     * it will enter into endless loop.
    var changedQty = calcBaseEnty.roundedValue - calcBaseEnty.stDistQty
    var shareQty   = calcBaseEnty.shareQty
    while (changedQty > 0) {
      calcBaseEnty.stLi.filter(_.distQty > 0).sortWith((a, b) => (a.distQty < b.distQty)).foreach(st => {
        if (changedQty > 0) {
          st.distQty_=(st.distQty + shareQty); st.setChangeType(StateChangeType.UPDATE)
          changedQty = (changedQty - shareQty)
        }
      })
    } //end of while    
    */
    calcBaseEnty
  } //end of doCalcForArticle

  def clearDistribution(calcBaseEnty: OMXDCalcBaseEntity): OMXDCalcBaseEntity = {
    calcBaseEnty.stLi.filter(_.distQty > 0).foreach(st => {
      st.distQty_=(0); st.setChangeType(StateChangeType.UPDATE)
    })
    calcBaseEnty
  } //end of doCalcForArticle

  /*Push Qty for Distribution Key*/
  def pushDistributionKey(calcBaseEnty: OMXDCalcBaseEntity, isPreferSt: Boolean = false) = {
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
              calcBaseEnty.stLi.filter(ele => ele.getStoreDistPercentage > 0f && ele.distQty > shareQty).sortWith((a, b) => a.distQty > b.distQty).foreach(eleSt => {
                (deviation > 0) match {
                  case true => {
                    eleSt.distQty_=(eleSt.distQty - shareQty)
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

  }
}//end of OMXDCalcRoutine