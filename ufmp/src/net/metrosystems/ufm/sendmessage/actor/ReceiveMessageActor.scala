package net.metrosystems.ufm.sendmessage.actor

import net.metrosystems.ufm.autoexport.StartAutoExp
import net.metrosystems.ufm.autoexport.AutoExport
import akka.actor.Actor
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.web.RootApp


case class StartMesgActor()
class ReceiveMessageActor extends Actor {

  def receive = {

    case mesg: StartMesgActor => {

      try {
        val notificationMesgCount = RootApp.glue.getNotificationMesgCount
        RootApp.notificationMesgStCountMap = notificationMesgCount._1
        RootApp.notificationMesgPuarCountMap = notificationMesgCount._2
        log.debug("notificationMesgCount :" +notificationMesgCount)
      } catch {
        case e: Exception => log.error("Auto export actor creation has failed")

      }
    }
  }

}