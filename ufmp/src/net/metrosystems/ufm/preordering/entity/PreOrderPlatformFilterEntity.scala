package net.metrosystems.ufm.preordering.entity

import java.util.Date
import java.lang.{Boolean => JBoolean}

case class PreOrderPlatformFilterEntity(
   private var orderDayFrom: Date,
   private var isSelected: Boolean
    ) {
    def getSel = isSelected
    def setSel_=(value: Boolean): Unit = {   
      isSelected = value
    }   
    
    def getOrderDayFrom = orderDayFrom
    def setOrderDayFrom_=(value: Date): Unit = {
      orderDayFrom = value
    }
}