package net.metrosystems.ufm.totalOrderAmount.entity

import scala.collection.mutable.HashMap

@serializable
case class TOAEntity (var supplNo: Int,var name: String,var values: HashMap[String, BigDecimal]){

}