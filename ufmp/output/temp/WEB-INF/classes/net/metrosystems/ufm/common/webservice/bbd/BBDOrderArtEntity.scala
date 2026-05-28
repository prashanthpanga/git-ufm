package net.metrosystems.ufm.common.webservice.bbd
import java.util.Date

/**
 * model class for Article Details
 */

case class BBDOrderArtEntity(artNumber: String,
                             packageType: Int,
                             sourceWarehouse: String,
                             expiration: Date,
                             quantity: Long) {

}