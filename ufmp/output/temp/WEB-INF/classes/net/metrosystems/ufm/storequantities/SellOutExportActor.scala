package net.metrosystems.ufm.storequantities


import akka.actor.Actor
import akka.actor.Props
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.ufm.storequantities.entity.StoreQtyArticleEntity
import net.metrosystems.base.util.DateUtil
import java.text.SimpleDateFormat
import net.metrosystems.ufm.common.calc.ArtVarGeb
import akka.routing.RoundRobinRouter
import akka.actor.Props
import akka.routing.Broadcast
import akka.actor.PoisonPill
import java.util.{Date, TimeZone}
import scala.collection.mutable.ListBuffer
import java.time.Instant


case class StartSellOut()

class SellOutExportActor() extends Actor {
  log.info("start of SellOutExportActor class ")
  lazy val isMovieEnable = RootApp.considerMovieService
  lazy val isMadoEnable = RootApp.considerMadoSales
  lazy val isMadoStatusFlag=RootApp.considerMadoStatusFlag
       var hmSQArtEntities = new ListBuffer[(ArtVarGeb, StoreQtyArticleEntity)]()
       if(isMovieEnable && isMadoEnable && isMadoStatusFlag){
       RootApp.glue.updateMadoSalesStatusFlag()
       val getSelloutFilter = RootApp.glue.getSelloutFilterEntity
       log.info("getSelloutFilter size"+getSelloutFilter.size)
       getSelloutFilter.foreach { ele => 
         val artID = new ArtVarGeb(ele._1, ele._2, ele._3)
          val oie = StoreQtyArticleEntity(ele._1,ele._2,ele._3,ele._4,ele._6,ele._5,null,0,0,0,0,0,0,null,0,false,0,0,false,false,null,null)
          hmSQArtEntities += ((artID, oie))
       }
       log.info("size of SellOutExportActor hmSQArtEntities prior: "+hmSQArtEntities.size)
       }
  
  def receive ={
      
   case mesg:StartSellOut =>{
   log.info("started  StartSellOut()")
   log.info("size of SellOutExportActor hmSQArtEntities after : "+hmSQArtEntities.size)
     try{
       if(isMovieEnable && !hmSQArtEntities.isEmpty ){
       if(RootApp.considerMovieIdam.equalsIgnoreCase("J")){
       val currentDate = new Date()
       val dfMoive = new SimpleDateFormat("yyyyMMdd")
       var (token, tokenExpiryTime) = RootApp.glue.requestToken()
       val bufferSeconds = 60
       val nrInstance = RootApp.nrOfMovieActors
       val roundRobinRouter =  RootApp.system.actorOf(Props[StockDetails].withRouter(RoundRobinRouter(nrInstance)))
       hmSQArtEntities.groupBy(element =>element._2.sortGrpNr).grouped(1).foreach{elee =>
         elee.map(ele=>{ 
          ele._2.grouped(1000).foreach { batch => // Process smaller batches (e.g., 1000 records at a time)
          batch.foreach { item =>  
          // Refresh token if needed
          if (Instant.now().isAfter(tokenExpiryTime.minusSeconds(bufferSeconds))) {
          val (newToken, newExpiryTime) = RootApp.glue.requestToken()
          token = newToken
          tokenExpiryTime = newExpiryTime
        }
          val listBuffer: ListBuffer[(ArtVarGeb, StoreQtyArticleEntity)] = ListBuffer(item)
          roundRobinRouter ! (listBuffer, ele._1.toString,token)
          
        }
      }
       })         
       }       
       roundRobinRouter ! Broadcast(PoisonPill)
       }
       else{
       val currentDate = new Date()
       val dfMoive = new SimpleDateFormat("yyyyMMdd")
       val nrInstance = RootApp.nrOfMovieActors
       val roundRobinRouter =  RootApp.system.actorOf(Props[StockDetails].withRouter(RoundRobinRouter(nrInstance)))
       hmSQArtEntities.groupBy(element =>element._2.sortGrpNr).grouped(1).foreach{elee =>
         elee.map(ele=>{ 
          ele._2.grouped(1000).foreach { batch => // Process smaller batches (e.g., 1000 records at a time)
          batch.foreach { item =>          
          val listBuffer: ListBuffer[(ArtVarGeb, StoreQtyArticleEntity)] = ListBuffer(item)
          roundRobinRouter ! (listBuffer, ele._1.toString, "")
          
        }
      }
       })         
       }       
       roundRobinRouter ! Broadcast(PoisonPill)
       }
       }
       log.info(" End of SellOutExportActor")   
     }
     catch {
    case e:Exception => log.error("SellOut export actor creation has failed")
    
  }
    }
  }
  
}