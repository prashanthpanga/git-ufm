package net.metrosystems.ufm.supplierassignment.entity

@serializable
case class SASupplierEntity {
  var supType: String = ""
  var ordNo = ""
  var supplNo = 0
  var supplName = ""
  var ordQty = 0f
  var bubp = 0f
  var suppMoq = 0f
  var suppOrdFactor: Boolean = false

}