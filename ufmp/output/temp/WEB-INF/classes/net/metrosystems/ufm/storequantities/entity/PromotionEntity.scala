package net.metrosystems.ufm.storequantities.entity

import java.util.Date
import net.metrosystems.base.persistence.Persistable

@serializable
case  class PromotionEntity (
    						   var promotionId:    Long
    						  ,var promotionPrice:Float
    						  ,var validFrom:Date
    						  ,var validTo:Date
    						  ,var abgang:Float
							) extends Persistable[StoreQtyArticleEntity] {
  
  
  val tablename = ""
}