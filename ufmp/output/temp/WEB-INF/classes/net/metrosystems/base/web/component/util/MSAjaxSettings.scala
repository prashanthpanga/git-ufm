package net.metrosystems.base.web.component.util


import org.apache.wicket.ajax.attributes.AjaxCallListener
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import org.apache.wicket.ajax.attributes.AjaxRequestAttributes
import scala.collection.mutable.ListBuffer
//import net.metrosystems.base.web.component.util.MSUpdateAttribs

object MSAjaxSettings {

  implicit val default = apply()
  implicit def convert(compSet: MSCompSettings) = { apply(compSet) }

  def apply(): MSAjaxSettings = apply(MSUpdateAttribs.alcList, MSCompSettings.settings)

  def apply(actionCallListenerList: ListBuffer[AjaxCallListener]): MSAjaxSettings = {
    apply(actionCallListenerList, MSUpdateAttribs.updateAjaxAttribsFct, MSCompSettings.settings)
  }

  def apply(actionCallListenerList: AjaxCallListener): MSAjaxSettings = {
    apply(ListBuffer(actionCallListenerList), MSUpdateAttribs.updateAjaxAttribsFct, MSCompSettings.settings)
  }

  def apply(updAjaxAttrFct: (AjaxRequestAttributes) => AjaxRequestAttributes): MSAjaxSettings = {
    apply(MSUpdateAttribs.alcList, updAjaxAttrFct, MSCompSettings.settings)
  }

  def apply(actionCallListener: AjaxCallListener, updAjaxAttrFct: (AjaxRequestAttributes) => AjaxRequestAttributes): MSAjaxSettings = {
    apply(ListBuffer(actionCallListener), updAjaxAttrFct, MSCompSettings.settings)
  }

  def apply(actionCallListenerList: ListBuffer[AjaxCallListener], updAjaxAttrFct: (AjaxRequestAttributes) => AjaxRequestAttributes): MSAjaxSettings = {
    apply(actionCallListenerList, updAjaxAttrFct, MSCompSettings.settings)
  }

  ////////////////////////////
  def apply(compSettings: MSCompSettings): MSAjaxSettings = apply(MSUpdateAttribs.alcList, compSettings)

  def apply(actionCallListenerList: AjaxCallListener, compSettings: MSCompSettings): MSAjaxSettings = {
    apply(ListBuffer(actionCallListenerList), MSUpdateAttribs.updateAjaxAttribsFct, compSettings)
  }

  def apply(actionCallListenerList: ListBuffer[AjaxCallListener], compSettings: MSCompSettings): MSAjaxSettings = {
    apply(actionCallListenerList, MSUpdateAttribs.updateAjaxAttribsFct, compSettings)
  }

  def apply(updAjaxAttrFct: (AjaxRequestAttributes) => AjaxRequestAttributes, compSettings: MSCompSettings): MSAjaxSettings = {
    apply(MSUpdateAttribs.alcList, updAjaxAttrFct, compSettings)
  }

  def apply(actionCallListener: AjaxCallListener, updAjaxAttrFct: (AjaxRequestAttributes) => AjaxRequestAttributes, compSettings: MSCompSettings): MSAjaxSettings = {
    apply(ListBuffer(actionCallListener), updAjaxAttrFct, compSettings)
  }

  def apply(actionCallListenerList: ListBuffer[AjaxCallListener], updAjaxAttrFct: (AjaxRequestAttributes) => AjaxRequestAttributes, compSettings: MSCompSettings): MSAjaxSettings = {
    new MSAjaxSettings() {
      var compSet = compSettings
      val aclList = actionCallListenerList
      val updateAjaxAttrbutesFct = updAjaxAttrFct
    }
  }

}

abstract class MSAjaxSettings extends Serializable {

  var compSet: MSCompSettings
  val aclList: ListBuffer[AjaxCallListener]
  val updateAjaxAttrbutesFct: (AjaxRequestAttributes) => AjaxRequestAttributes
}