package net.metrosystems.ufm.stockassignment.entity

import net.metrosystems.base.persistence.Persistable

@serializable
case class StockAssignAssortEntity(var projektID: Int,var assrtName: String, var puar: Int, var assortType: Int) extends Persistable[StockAssignAssortEntity]{
 val tablename = "ZB_ASSORTMENT_FILTER_VIEW" 
}

