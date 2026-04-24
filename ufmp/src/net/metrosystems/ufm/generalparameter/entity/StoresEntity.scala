package net.metrosystems.ufm.generalparameter.entity

import net.metrosystems.base.util.StateChange

@serializable
case class StoresEntity extends StateChange{
	var storeNr:Int = 0
	var hierNr:Int = 0
	var storeName = ""
	var selected = false
	var numbAttachedRegionDCs = 0
	var deliverySplitPossible = false
}