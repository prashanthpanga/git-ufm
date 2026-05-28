package net.metrosystems.base.web.ufmlogin.entity

import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.generalparameter.entity.PuarchaseAreaEntity
import net.metrosystems.ufm.generalparameter.entity.SalesLineEntity
import net.metrosystems.ufm.generalparameter.entity.StoresEntity

@serializable
case class UFMUserEntity extends UserEntity{
	var responsibleSLs= ListBuffer[SalesLineEntity]()
	var responsibleStores= ListBuffer[StoresEntity]()
	var responsiblePUARs= ListBuffer[PuarchaseAreaEntity]()
	var responsibleWHGs= ListBuffer[Int]()
	var addrStreet = ""
	var addrHouseNr = ""
	var addrCity = ""
	var addrPostalCode = 0
	var errorMsg = ""
	  
	def addWHGs(whg:Int):Unit = responsibleWHGs.+=(whg)
}