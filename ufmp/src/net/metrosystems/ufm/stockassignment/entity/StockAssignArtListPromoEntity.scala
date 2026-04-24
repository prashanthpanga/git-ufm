package net.metrosystems.ufm.stockassignment.entity

@serializable
case class StockAssignArtListPromoEntity (artNo: Int, variant: Int, bdlNo: Int){

  val tablename = "nb_werb_artikel"
}