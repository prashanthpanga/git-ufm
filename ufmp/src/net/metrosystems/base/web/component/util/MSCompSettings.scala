package net.metrosystems.base.web.component.util

import scala.Option

object MSCompSettings {
  implicit val settings = new MSCompSettings(MSCompVisibility.defVis, MSCompEnabled.defEn, MSCompOnConfigure.defOnConf)

  
  def apply(isVisible: ()=>Boolean) = {
    new MSCompSettings(isVisible, MSCompEnabled.defEn, MSCompOnConfigure.defOnConf)
  }

  def apply(isVisible:()=> Boolean, isEnabled: ()=>Boolean) = {
    new MSCompSettings(isVisible, isEnabled, MSCompOnConfigure.defOnConf)
  }

  def apply(isVisible: ()=>Boolean, isEnabled: ()=>Boolean, onConf: () => Unit) = {
    new MSCompSettings(isVisible, isEnabled, onConf)
  }

//  def apply(isVisible: Boolean, onConf: () => Unit) = {
//    new MSCompSettings(Option(isVisible), None, Option(onConf))
//  }
//
//  def apply(onConf: () => Unit, isEnabled: ()=>Boolean) = {
//    new MSCompSettings(None, Option(isEnabled), Option(onConf))
//  }
//  def apply(onConf: () => Unit) = {
//    new MSCompSettings(None, None, Option(onConf))
//  }
//
//  def apply() {
//    new MSCompSettings(None, None, None)
//  }

  //  case classes have their own unapply default
  //  def unapply(config: MSCompSettings) =(config.visibility, config.enabability, config.onConf) 
}

class MSCompSettings(val visibility: ()=>Boolean, val enabability: ()=>Boolean, val onConf: () => Unit) extends Serializable {
  //  implicit val settings = new MSCompSettings(None, None, None)
}