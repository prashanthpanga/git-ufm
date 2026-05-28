package net.metrosystems.base.web.component.wmc

import net.metrosystems.base.web.component.util.{ MSCompEnabled, MSCompOnConfigure, MSCompSettings, MSCompVisibility }
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.AttributeModifier

object MSWebMarkupContainer {
  def apply(id: String)(implicit settings: MSCompSettings): MSWebMarkupContainer =
    new MSWebMarkupContainer(id) with MSCompOnConfigure with MSCompEnabled with MSCompVisibility {
      var msSettings = settings
    }
  
  def apply(id: String, toolTip: String = null)(implicit settings: MSCompSettings): MSWebMarkupContainer ={
    val msWmc = apply(id)
    if(toolTip != null && id.equals("supNoWmc")){ 
      msWmc.add(new AttributeModifier("data-tooltip", toolTip))
      msWmc.add(new AttributeModifier("class","saTooltipClassR"))
    }else if(toolTip != null && id.equals("stkOrdSuppNameWmc")){ 
      msWmc.add(new AttributeModifier("data-tooltip", toolTip))
      msWmc.add(new AttributeModifier("class","soTooltipClass"))
}
    else if(toolTip != null){ 
      msWmc.add(new AttributeModifier("data-tooltip", toolTip))
      msWmc.add(new AttributeModifier("class","saTooltipClass"))
    }
    msWmc
  }
}

class MSWebMarkupContainer(id: String) extends WebMarkupContainer(id) { }


 