package net.metrosystems.ufm.storequantities.entity

import java.util.Date
@serializable
case class SQMoveHistoryEntity( var sgNr:Int,
                              var artNr:Int,
                              var varNr:Int,
                              var gebiNr:Int,
                              var stock:Float,
                              var lastRecipe:(Date,Float)=(null,0.0f),
                              var lastWOCorr:(Date,Float)=(null,0.0f),
                              var lastStockCorr:(Date,Float)=(null,0.0f),
                              var lastSales:(Date,Float)=(null,0.0f)
                              ) {
  
}