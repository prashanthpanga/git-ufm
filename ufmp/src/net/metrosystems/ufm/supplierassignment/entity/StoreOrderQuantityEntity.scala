package net.metrosystems.ufm.supplierassignment.entity
import net.metrosystems.ufm.common.calc.ArtVarGeb

case class StoreOrderQuantityEntity(art_nr: Int,
                                varno: Int,
                                gebi: Int,
                                avg: ArtVarGeb,
                                lager_lief_nr: Int,
                                storeOrderQuantity: Float
                                ) {

}