package net.metrosystems.ufm.autoexport

import akka.actor.Actor
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger._


case class AutoExpCmd( autoExpEntity: AutoExportEntity) 
case class StartAutoExp()

class ExportActor() extends Actor {
  
  def receive ={
      
   case mesg:StartAutoExp =>{
   
     try{
       /*if(!RootApp.isAutoExpStartedInContainer && RootApp.glue.isAutoExportJobStarted()) {log.info("Auto export job already started, sheduler job has canceled"); RootApp.cancellable.cancel()}
       else {if(!RootApp.isAutoExpStartedInContainer){RootApp.isAutoExpStartedInContainer = true;RootApp.glue.updateAutoExpStatus(1)}
         new AutoExport().startAutoExport()}*/
       new AutoExport().startAutoExport()
     }
     catch {
    case e:Exception => log.error("Auto export actor creation has failed")
    
  }
    }
  }
  
}