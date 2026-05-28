package net.metrosystems.ufm.vkpricemaintenance

import akka.actor.Actor
import net.metrosystems.ufm.autoexport.StartAutoExp
import net.metrosystems.ufm.vkpricemaintenance.entity.VKPMWSGlue
import net.metrosystems.base.util.UFMLogger._

class VKPMResponseActor extends Actor  {
  
  def receive ={     
   case mesg:StartAutoExp =>{
     new VKPMWSGlue().isEmptyClipboard()
     
   }
   }

}