package net.metrosystems.ufm.storequantities.entity

case class SelloutDetailsEntity(
                   articleNo: Int,
                   variant: Int,
                   bundleNo: Int,
                   locationId: Int,
                   markDownStock: Float,
                   markDownStockSales:Float,
                   ekbundleNo:Int
    ){
  
}