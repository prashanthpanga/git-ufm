package net.metrosystems.ufm.common.util.storeadlinfo.entity

import net.metrosystems.ufm.common.calc.ArtVarGeb

case class StoreUFOInfoEntity(
        artNo:Int,
        varNo:Int,
        gebiNr:Int,
        storeHierLfd:Int,
        standardSales:Float,
        promoSales:Float,
        openOrdersToday:Float= 0f,
        openOrdersFuture:Float = 0f,
        storeStock: Float = 0f){
  var avg = ArtVarGeb(artNo,varNo,gebiNr)
}