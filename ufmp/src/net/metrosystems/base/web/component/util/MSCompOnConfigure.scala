package net.metrosystems.base.web.component.util

import org.apache.wicket.Component
object MSCompOnConfigure{
    val defOnConf= ()=>{}
}

trait MSCompOnConfigure extends Component {
  //  self type can not access protected methods like onConfiure, therefore this class extends component
  //	this : Component => 
  
  // defined in MSCompSettings, defaults are defined in companionObjects of traits
  var msSettings: MSCompSettings

  override def onConfigure() = {
    super.onConfigure()
    // execute onConf
    msSettings.onConf()
  }
}