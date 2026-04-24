package net.metrosystems.base.web.component.util
object MSCompVisibility {
   val defVis = ()=>true
}

trait MSCompVisibility extends MSCompOnConfigure {
  // defined in MSCompSettings, defaults are defined in companionObjects of traits
  implicit var msSettings: MSCompSettings
  override def onConfigure() {
    super.onConfigure()
    this.setVisible(msSettings.visibility())
  }
}