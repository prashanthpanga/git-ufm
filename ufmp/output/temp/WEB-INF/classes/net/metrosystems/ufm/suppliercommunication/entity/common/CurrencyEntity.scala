package net.metrosystems.ufm.suppliercommunication.entity.common

import java.math.BigDecimal

@serializable
case class CurrencyEntity(localeCurrency:String,foreignCurrency:String,localeInForeignCurrencyFactor:BigDecimal) {

}