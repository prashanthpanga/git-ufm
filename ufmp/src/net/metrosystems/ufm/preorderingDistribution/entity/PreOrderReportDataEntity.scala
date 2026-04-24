package net.metrosystems.ufm.preorderingDistribution.entity

import java.util.Date
import net.metrosystems.base.util.DateUtil

@serializable
case class PreOrderReportDataEntity(
  var id_no: Int,
  var id_description: String,
  var st_cap_from: Date=DateUtil.today,
  var st_cap_to: Date=DateUtil.today,
  var st_sale_from: Date=DateUtil.today,
  var st_sale_to:Date=DateUtil.today,
  var projekt_name: String,
  var flowtype: String,
  var art_nr: Int,
  var var_nr: Int,
  var sbn: Int,
  var bbn: Int,
  var art_description: String,
  var dc_del_day: Date=DateUtil.today,
  var st_del_day: Date=DateUtil.today,
  var sid: Int,
  var store_desc: String,
  var dc: Int,
  var supp: String,
  var qty: Float =0f,
  var pt: String)
{

}