package net.metrosystems.ufm.storequantities.entity
 case class SQStockSummaryEntity(val availableStock: Float,
                                 val blockedStock: Float,
                                 val normalStock: Float,
                                 val markDownStock: Float,
                                 val reservation: Float,
                                 val systemStock: Float)