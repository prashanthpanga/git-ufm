package net.metrosystems.ufm.common.webservice.OBU

import java.util.Date

case class OBUProjEntity(
    var isSA: Boolean,
    var proId: String,
    var proName: String,
    var cutOff: Int,
    var puar: Int,
    var slHierNo: Int,
    var slNo: Int,
    var ordDate: Date,
    var delDate: Date,
    var corrDcDelDay: Date,
    var ordType: String,
    var mode: String,
    var view: String,
    var articlesWithQuantitiesEnabled: Boolean,
    var storesWithQuantitiesEnabled: Boolean,
    var storeGroupID: String,
    var AutoExport_flagStatus: Int,
    var cot: String,
    var isAutoExport: Boolean,
    var proType: Int,
    var pushThrough: Boolean) {
  
}