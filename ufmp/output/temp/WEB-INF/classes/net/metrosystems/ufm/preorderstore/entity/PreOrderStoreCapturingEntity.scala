package net.metrosystems.ufm.preorderstore.entity

import java.util.Date

/**
 * PreOrderStoreCapturingEntity hold's the Definition
 * information for select filter purpose
 */
case class PreOrderStoreCapturingEntity(salesPeriodFrom: Date,
                                        salesPeriodTo: Date,
                                        captureFrom: Date,
                                        captureTo: Date,
                                        salesDescription: String,
                                        hier_lfd: Int,
                                        status: String) {

}