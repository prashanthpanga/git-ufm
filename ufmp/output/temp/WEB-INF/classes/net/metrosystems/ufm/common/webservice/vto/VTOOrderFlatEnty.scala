package net.metrosystems.ufm.common.webservice.vto

import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb

case class VTOOrderFlatEnty(ordNo: Int,
                            ordType: String,
                            ordDay: Date,
                            delDay: Date,
                            suppNo: Int,
                            suppName: String,
                            dcNo: Int,
                            projectId: Long,
                            ord_tid: Int,
                            art: Int,
                            varient: Int,
                            gebi: Int,
                            subSys: Int,
                            phyQty: Float,
                            ordQty: Float,
                            distQty: Float,
                            price: Float,
                            projArtId: Int,
                            articleStatus: String,
                            ordStatus: String,
                            orgOrdQty: Float,
                            orgPrice: Float){
  def avg = ArtVarGeb(art, varient, gebi)
  var oldDelDay: Date = null
  var vorbest_id = 0l
  var wws_head_status: Int = 0
  var wws_child_status: Int = 0
  var newOrdNo: Int = 0
}