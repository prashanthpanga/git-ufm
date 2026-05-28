package net.metrosystems.ufm.multisupplierassign.entity

class MultiSupplierEntity(var multiSuppID :Int,var supNo: Int,
  var supName: String,
  var percentage: Integer,
  var updateStatus:Boolean
 ) extends Serializable {
  
  var tabIndexValue = 0
  
}