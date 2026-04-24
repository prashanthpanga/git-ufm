package net.metrosystems.test.mixinprocess

/**
 * see MboCompHier - it will explain how SEPARATION of CONCERNS is done in UFM+
 */
trait MboProcess1 extends MboCompHier {
  
  def doButAction() = {
    println( "juhu")
  }

}