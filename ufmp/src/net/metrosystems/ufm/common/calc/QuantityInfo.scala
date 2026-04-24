package net.metrosystems.ufm.common.calc

class QuantityInfo(val moq: Short, val multiFactor: Boolean) {
  
  override def equals(other: Any): Boolean =
    other match {
      case that: QuantityInfo =>
        (that canEqual this) &&
          moq == that.moq &&
          multiFactor == that.multiFactor //&&
//          wishQuantity == that.wishQuantity
      case _ => false
    }
  
  def canEqual(other: Any): Boolean = other.isInstanceOf[QuantityInfo]

  override def hashCode: Int = 41 * (41 * (41 + moq.hashCode) + multiFactor.hashCode)	// + wishQuantity.hashCode
  override def toString = moq.toString() + "|" + multiFactor.toString 					//+ "|" + wishQuantity.toString
}