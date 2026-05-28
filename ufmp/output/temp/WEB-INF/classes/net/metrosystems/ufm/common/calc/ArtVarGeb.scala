package net.metrosystems.ufm.common.calc

import net.metrosystems.base.util.UFMLogger.log

case class ArtVarGeb(artNo: Int, varNo: Int, gebNo: Int) {

  override def equals(other: Any): Boolean =
    other match {
      case that: ArtVarGeb =>
        (that canEqual this) &&
          artNo == that.artNo &&
          varNo == that.varNo &&
          gebNo == that.gebNo
      case _ => false
    }

  def canEqual(other: Any): Boolean = other.isInstanceOf[ArtVarGeb]

  override def hashCode: Int = 41 * (41 * (41 + artNo.hashCode) + varNo.hashCode) + gebNo.hashCode

  override def toString = artNo.toString() + "|" + varNo.toString + "|" + gebNo.toString

  def compareTo(other: ArtVarGeb): Int = {
    var retVal = 0
    try {

      if (other != null) {
        retVal = artNo.compareTo(other.artNo)
        if (retVal == 0) {
          retVal = varNo.compareTo(other.varNo)
          if (retVal == 0) {
            retVal = gebNo.compareTo(other.gebNo)
          }
        }
      }
    } catch {
      case e: Exception => log.error("ArtVarGebi compareTo failed () -> ", e)
    }
    retVal
  }
  
  
}