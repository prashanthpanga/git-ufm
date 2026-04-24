package net.metrosystems.ufm.common.webservice.fileuploadservice

import java.util.Date
import scala.annotation.serializable
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.web.RootAppConstants

@serializable
case class FileuploadOIGroupEntity(var puar: Int,
  var artNo: Int,
  var varNo: Int,
  var bundleNo : Int,
  var projektartikelId:Int,
  var dcNr:Int,  
  var delDay:Date,
  var projID: Long,
  var assortType:Int = -1) {
  def avg = new ArtVarGeb(artNo, varNo, bundleNo)
  def isSTAS:Boolean     = (assortType == RootAppConstants.STAS)
  def isBBXDAuto:Boolean = (assortType == RootAppConstants.BBXDAUTO)
  def isBBXD:Boolean     = (assortType == RootAppConstants.BBXD)
  def isOrdDist:Boolean     = (isSTAS || isBBXDAuto)     
}