package net.metrosystems.base.web.component.image

import org.apache.wicket.markup.html.panel.Panel

class TrafficLight(id: String, f: => Byte) extends Panel(id) {	
	addRequiredImage(f)
	def addRequiredImage(term: Byte) {
    term match {
      case 1 => this add new GreenCircle("img_req")
      case 2 => this add new RedCircle("img_req") 
      case 3 => this add new PlusSign("img_req")
      case 4 => this add new Blank("img_req")
      case 5 => this add new PlusSignDisable("img_req")
      case 6 => this add new FairShareCalcDisabled("img_req")
      case 7 => this add new FairShareCalc("img_req")
      case 8=> this add new YellowCircle("img_req")
      case 9=> this add new FactorCalcDisable("img_req")
      case 10=> this add new FactorCalc("img_req")
      case _ => this add new GreenCircle("img_req")        
    }
  }
}//end of class.