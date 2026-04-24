package net.metrosystems.ufm.generalparameter.entity
import java.lang.{ Boolean => JBoolean }
import net.metrosystems.base.persistence.Persistable
case class RowselectorEntity(var commercialsupplier: JBoolean = true,
    var orderdays: JBoolean= true,
    var leadtime: JBoolean= true,
    var delivertytime: JBoolean= true,
    var nextOrderDay: JBoolean= true,
    var nextDelieveryday : JBoolean= true,
    var overnxtordday:JBoolean=true,
   var  overnxtdeldate:JBoolean=true,
   var monSellOut:JBoolean=true,
   var sellOut:JBoolean=true) {

}