package net.metrosystems.ufm.storequantities.entity

case class SQOpenOrdersEntity(val deliveryDate: String,
                              val orderNumber: String,
                              val promotionId: Int,
                              val supplierNumber: Int,
                              val quantity: Int)