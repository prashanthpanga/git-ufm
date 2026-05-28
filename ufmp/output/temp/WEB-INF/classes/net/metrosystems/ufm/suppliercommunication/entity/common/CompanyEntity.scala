package net.metrosystems.ufm.suppliercommunication.entity.common

import java.math.BigInteger

case class CompanyEntity(name:String =""
						,address:String ="",
						zipCode:String ="",
						city:String ="",
						adrKey:BigInteger = new BigInteger("0"),
						title:String ="") {
   
}