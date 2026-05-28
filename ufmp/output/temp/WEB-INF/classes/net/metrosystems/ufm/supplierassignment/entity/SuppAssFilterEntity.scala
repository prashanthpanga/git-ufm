package net.metrosystems.ufm.supplierassignment.entity
import java.util.Date

case class SuppAssFilterEntity (var projectId: Long
    							, var orderDate: Date
    							, var deliveryDayDC: Date
    							, var deliveryDayStore: Date
    							, var cutOff: Int) {
  

}