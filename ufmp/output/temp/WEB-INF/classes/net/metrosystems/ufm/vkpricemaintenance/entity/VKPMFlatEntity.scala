package net.metrosystems.ufm.vkpricemaintenance.entity

import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.DateUtil

case class VKPMFlatEntity(artNr: Int,
                          varNr: Int,
                          gebiNr: Int,
                          dcNr: Int,
                          avbp: Float,
                          var weightedRatio: Float,
                          avnnek: Float,
                          var vkGebiNr: Int
                          ,var _dcValidTill:java.util.Date =DateUtil.infiniteUtilDate){
   //var vkGebiNr: Int = 0
   var subSysNr: Int = _
   var gebi: Int = 0
   var withOutStock=false
   val avg = ArtVarGeb(artNr,varNr,gebiNr)
}