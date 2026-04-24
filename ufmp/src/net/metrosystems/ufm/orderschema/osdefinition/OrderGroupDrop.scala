package net.metrosystems.ufm.orderschema.osdefinition
import net.metrosystems.base.persistence.Persistable
@serializable
class OrderGroupDrop(id1: String, name1: String)   {
var id:String =id1
var name: String =name1
var display: String =""+id+" "+name
override def toString(): String = { ""+id +" - "+name}
}