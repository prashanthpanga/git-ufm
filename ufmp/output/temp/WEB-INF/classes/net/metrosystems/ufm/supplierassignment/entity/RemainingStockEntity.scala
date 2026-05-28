package net.metrosystems.ufm.supplierassignment.entity
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.util.Date

case class RemainingStockEntity(art_nr: Int,
                                varno: Int,
                                gebi: Int,
                                avg: ArtVarGeb,
                                lager_lief_nr: Int,
                                remStk: Float,
                                oldestDeliveryDay: Date) {

}