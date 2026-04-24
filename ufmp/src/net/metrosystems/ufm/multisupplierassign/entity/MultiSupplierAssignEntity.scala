package net.metrosystems.ufm.multisupplierassign.entity

import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.web.RootAppConstants

@serializable
case class MultiSupplierAssignEntity(
  var multiSuppID: Int, var artNr: Int,
  var artDesc: String,
  var varNr: Int,
  var gebiNr: Int,
  var dcNr: Int,
  var suppList: ListBuffer[MultiSupplierEntity],
  var stateChange: Boolean,
  var roundStatus: Boolean) {

  def avg = ArtVarGeb(artNr, varNr, gebiNr)
  var traficLightequalsZero= false
  var traficLightgreater100 = false
  var traficLightlesser100 = false
  var traficLightequal100= false
  var totalPercentVal = 0
  var reDiststatusCheck=0
  var withPercenatges = false
  
  /**
   * To get the traffic light signal related code to % gap .
   */
  def getSignalCodeForPerCentCheck() = {
    var sum = 0
    suppList.foreach { ele => sum += ele.percentage.toInt }
    if (sum == 100) traficLightequal100 = true else traficLightequal100 = false
    if ( sum == 0) traficLightequalsZero = true else traficLightequalsZero = false
    if (sum > 100) traficLightgreater100 = true else traficLightgreater100 = false
    if (sum < 100 && sum.toString != "0") traficLightlesser100 = true else traficLightlesser100 = false
  }

  /**
   * To get the total percentage of all suppliers
   */
  def setTotalPercentage() = {

    suppList.foreach { ele => totalPercentVal += ele.percentage.toInt }
    
  }
  
   /**
   * To set the total percentage of all suppliers
   */
/*  def setMultiSupplierscheckandWithQuantitiesCheck() = {

    if(suppList.filter( ele => ele.supNo!=0 ).size >1)
    {
     multiSuppliersCheck=true
    }

  }*/
}