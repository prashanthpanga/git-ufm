package net.metrosystems.ufm.storetourmaintenance.entity

import net.metrosystems.base.util.StateChange
import java.util.Date
import scala.collection.mutable.ListBuffer


case class STMPanelEntity(var storeid: Int,
                          var store_desc: String,
                          var hier_lfd: Int,
                          var storeTour1: Boolean = false,
                          var storeTour2: Boolean = false,
                          var storeTour3: Boolean = false,
                          var storeTour4: Boolean = false,
                          var id: Int,
                          var validFrom: Date,
                          var validTo: Date,
                          var articleQtyList: ListBuffer[STMStQtyEntity] = ListBuffer.empty) extends StateChange {
  def isQty1Avaialble = articleQtyList.filter(_.Qty1 > 0.00).size > 0
  def isQty2Available = articleQtyList.filter(_.Qty2 > 0.00).size > 0
  def isQty3Available = articleQtyList.filter(_.Qty3 > 0.00).size > 0
  def isQty4Available = articleQtyList.filter(_.Qty4 > 0.00).size > 0

}

