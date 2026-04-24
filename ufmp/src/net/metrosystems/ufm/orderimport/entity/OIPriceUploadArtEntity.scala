package net.metrosystems.ufm.orderimport.entity

case class OIPriceUploadArtEntity(var art: Int,
  var variant: Int,
  var gebi: Int,
  var suppNo:Option[Int],
  var ordPrice :Float
  ) {
  
}