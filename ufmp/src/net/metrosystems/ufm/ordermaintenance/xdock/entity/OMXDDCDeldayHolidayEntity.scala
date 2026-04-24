package net.metrosystems.ufm.ordermaintenance.xdock.entity

import java.util.Date

case class OMXDDCDeldayHolidayEntity(
    var dcNo:Int,
    var delday:String,
    var recalculatedDelday:Date,
    var changed:Boolean=false,
    var submitbutton:Boolean=true) {

}

