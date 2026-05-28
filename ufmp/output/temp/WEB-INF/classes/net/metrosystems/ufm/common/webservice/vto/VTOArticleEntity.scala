package net.metrosystems.ufm.common.webservice.vto

import java.util.Date

/**
 * model class for Article Details
 */
case class VTOArticleEntity(projecktId: Long,
                            puar: Int,
                            orderNo: Long,
                            ordType: String,
                            cot: Int,
                            articleNo: Int,
                            varientNo: Int,
                            bundleNo: Int,
                            tid: Long,
                            tid_lief: Long,
                            supplierNo: Int,
                            dcNo: Int,
                            expNr: Int,
                            dsdHierLfd: Int,
                            orderDate: Date,
                            deliveryDate: Date,
                            best_status:String ="",
                            bestell_xd_id: Int)