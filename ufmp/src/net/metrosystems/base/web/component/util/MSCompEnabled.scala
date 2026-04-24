package net.metrosystems.base.web.component.util
object MSCompEnabled{
  val defEn = ()=>{true}
}

trait MSCompEnabled extends MSCompOnConfigure {
    // defined in MSCompSettings, defaults are defined in companionObjects of traits
  implicit var msSettings: MSCompSettings
  override def onConfigure() {
    super.onConfigure    
//    println("mssettIngs.enabability: " + msSettings.enabability())
    setEnabled(msSettings.enabability())
  }
}