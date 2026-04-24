package net.metrosystems.base.web.welcome.entity

import scala.annotation.serializable
import java.util.Date

/**
 * model class for project details
 */
@serializable
case class ToDoProjExpEntity(assortment: String,
                             projecktId: Long,
                             puar: Int,
                             flowType: String,
                             dc: String,
                             cot: String,
                             cutOffTime: String,
                             port: String,
                             delDay: Date,
                             positions: Int,
							 isAutoExpAllowed: Boolean,
                             expStatus: String)  