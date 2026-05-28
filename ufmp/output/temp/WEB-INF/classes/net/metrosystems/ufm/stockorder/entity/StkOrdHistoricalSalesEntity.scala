package net.metrosystems.ufm.stockorder.entity


@serializable
case class StkOrdHistoricalSalesEntity(var year:Int,
                                       var week:Int,
                                       var artNr:Int,
                                       var varNr:Int,
                                       var gebiNr:Int,
                                       var dcNr:Int,
                                       var Sales:Int
    
    ) {
  
}