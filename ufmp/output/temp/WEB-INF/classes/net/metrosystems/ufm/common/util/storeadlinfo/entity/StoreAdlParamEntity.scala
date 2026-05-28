package net.metrosystems.ufm.common.util.storeadlinfo.entity

import scala.annotation.serializable
import net.metrosystems.ufm.common.calc.ArtVarGeb

/**
 * An entity which holds parameters related to promo and strore information
 */
@serializable
case class StoreAdlParamEntity (avg:ArtVarGeb, var artDesc: String, var dcNo:String, var storeId:Int) 