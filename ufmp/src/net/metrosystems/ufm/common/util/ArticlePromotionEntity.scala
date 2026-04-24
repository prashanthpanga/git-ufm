package net.metrosystems.ufm.common.util

import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb

case class ArticlePromotionEntity (
                    var artNr:Int,
                    var varNr:Int,
                    var ekGebiNr:Int,
                    var vkGebiNr:Int =0,
                   var promotionId:    Long
                  ,var promotionPrice:Float
                  ,var validFrom:Date
                  ,var validTo:Date
                  ,var abgang:Float
                  , var budget:Float = 0.0f
                  ,var salesPrice:Float=0f
                  ,var promoType: String
                  ){
  var avg = ArtVarGeb(artNr, varNr, ekGebiNr)
  def remBudget = if(budget > 0 )budget-abgang else "" 
}