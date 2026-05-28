package net.metrosystems.ufm.orderinfo.entity

@serializable
case class StoreSearchEntity (
                    var id : Int,
                    var hid : Int,
                    var name: String,
                    var isSelected:Boolean = false
  
)