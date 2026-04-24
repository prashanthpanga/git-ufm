package net.metrosystems.ufm.stockassignment.entity

import net.metrosystems.base.persistence.Persistable

case class StockAssignPromoEntity(promoId: Int) extends Persistable[StockAssignPromoEntity]{

  val tablename = "nb_werb_artikel"
}