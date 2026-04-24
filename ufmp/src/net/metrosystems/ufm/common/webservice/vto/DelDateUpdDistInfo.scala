package net.metrosystems.ufm.common.webservice.vto

import java.util.Date

case class DelDateUpdDistInfo(orderNo: Long,
                              tid: Long,
                              tid_lief: Long,
                              projectId: Long,
                              projArtID: Int,
                              artNo: Int,
                              varNo: Int,
                              bundleNo: Int,
                              subSysNo: Int,
                              suppNo: Int,
                              dc: Int,
                              puarId: Int,
                              hierLfd: Int,
                              stocOrderDate: Date,
                              stocDeliveryDate: Date,
                              distOrderDate: Date,
                              distDeliveryDate: Date,
                              ordType: String)