package net.metrosystems.ufm.preorderstore

import net.metrosystems.ufm.preorderstore.entity.PreOrderStoreFilterEntity

@serializable
class PreOrderStoreValidation(mainScreen: PreOrderStoreScreen) {

  def isValidFilterCriteria(filterEnty: PreOrderStoreFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    ((filterEnty.capturingPeriod != null && !filterEnty.capturingPeriod.isEmpty())
      || (filterEnty.salesPeriod != null && !filterEnty.salesPeriod.isEmpty())
      || (filterEnty.salesDescription != null && !filterEnty.salesDescription.isEmpty())) match {
        case true  => //Nothing
        case false => sb = new StringBuffer(mainScreen.getKeyVal("anyOneMustbeReq"))
      }
    sb
  }

}