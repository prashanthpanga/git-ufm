package net.metrosystems.ufm.preorderstore.entity

import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.StateChange
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.StateChangeType

/**
 * PreOrderStoreInfoEntity hold's the store info
 */
case class PreOrderStoreInfoEntity(avg: ArtVarGeb,
                                   delDayId: Long,
                                   storeId: Long,
                                   sid: String,
                                   hierLfd: Int,
                                   private var _storeQty: Float,
                                   dc: Int) extends StateChange {

  /*
   * setters & getters
   * */
  def getStoreQty = UFMUtils.RoundFloat(_storeQty, 2)
  def setStoreQty_=(value: Float): Unit = {
    setChangeType(StateChangeType.UPDATE)
    _storeQty = value
  }

}