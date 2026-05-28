package net.metrosystems.ufm.suppliercommunication.entity

import java.math.{ BigDecimal, BigInteger }
import scala.reflect._
import scala.collection.JavaConversions._
import java.util.Date
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.suppliercommunication.entity.common.FormaterUtil
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.lang.Double

@serializable
case class SCHelperEnity extends CommonEntity {

  var promotionID: BigInteger = null
  var supplierArticleNumber: String = null
  var buyingEAN: BigInteger = null
  var actualBuyingPrice: BigDecimal = null //it may be present price
  var variantDescriptionForeign: String = null
  var bundleDescriptionStringPart: String = null
  var bundleDescriptionCombined: String = null
  var quantityFactor:String =null 
  var artDesInSuppLanguage: String = null
  var describedLanguage : String = null

  def avg = ArtVarGeb(articleNumber, variantNumber, bundleNumber)

}