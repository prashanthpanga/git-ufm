package net.metrosystems.ufm.storequantities.entity

import java.sql.{ CallableStatement, Connection, PreparedStatement, ResultSet, SQLException }
import scala.concurrent.duration._
import akka.actor.Actor
import akka.actor.actorRef2Scala
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import scala.concurrent.duration._
import akka.actor.Actor
import akka.actor.actorRef2Scala
import akka.pattern.ask
import java.util.Date
import akka.util.Timeout
import akka.actor.Props
import akka.actor.UnstartedCell
import akka.actor.Stash

case object WakeUp

class EkPriceActor extends Actor {
  implicit val ec = RootApp.system.dispatcher
  /*
   * The EkPrice for the given entity is collected and sent to the destination actor.
   */
  def receive = {

    case task: EKVKPriceSingle => {
      val result = getEkPrice(task.params, task.sqaEntity)
      val sqaE = task.sqaEntity
      val avg = ArtVarGeb(sqaE.artNr, sqaE.varNr, sqaE.gebiNr)
      task.destination ! EKPriceResult(avg, result)
      //these lines are only to test purpose in order to get stable duration for data base request
      //      //    val starttime = new Date().getTime()
      //      context.become({
      //        case task: EKVKPriceSingle => stash()
      //        case WakeUp => {
      //          context.unbecome();
      //          unstashAll()
      //        }
      //      }, discardOld = false)
      //      context.system.scheduler.scheduleOnce((300.milliseconds), self, WakeUp)
    }

    case _ => log.info(" got in EKPriceWorker an unspec message")
  }
  //Gets the EKprice for the Given StoreQtyArticleEntity
  def getEkPrice(params: StoreQtySelectedFilterEntity, sqaEntity: StoreQtyArticleEntity) = {
    val con = RootApp.datasource.getConnection()
    var stmt: CallableStatement = null
    var finishedSuccessful: Boolean = false
    val actorType: String = "EK"
    var result = 0f
    try {

      log.debug(" EkPriceActor starting... ")

      stmt = con.prepareCall("{ ? = call za003k00.ZA003P10_GET_REKE_EUR(?, ?, ?, ?,?,?,?,?,?)}")

      //	     hmSQrdInf.foreach(eleArt => {
			    stmt.registerOutParameter(1, java.sql.Types.FLOAT)
      stmt.setInt(2, sqaEntity.artNr)
      stmt.setInt(3, sqaEntity.varNr)
      stmt.setInt(4, sqaEntity.gebiNr)
      stmt.setInt(5, sqaEntity.salesBdl)
      stmt.setInt(6, sqaEntity.dcNr)
			  	stmt.setInt(7, params.storeHierLfd.toInt)
			  	stmt.setDate(8, DateUtil.toSqlDate(params.ordDay))
			  	stmt.setNull(9, java.sql.Types.INTEGER)
			  	stmt.setInt(10, 1)   // always 1 

				/* Execute the procedure call */
				stmt.execute()

				val objStoreHier = stmt.getObject(1)
      if (objStoreHier != null) result = (objStoreHier.asInstanceOf[Double]).toFloat
				else  {
        stmt.setInt(7, sqaEntity.slHierLfd)
        stmt.execute()
					val objSLHier = stmt.getObject(1)
        if (objSLHier != null) result = (objSLHier.asInstanceOf[Double]).toFloat
				}
      //	     }) // end of loop
	     finishedSuccessful = true
    } catch {
      case e: Exception =>
        log.error(" EkPriceActor() failed " ,e)
        throw e
    } finally {
      if (stmt != null) stmt.close()
      if (con != null) con.close()
      //      coordActor ! (actorType,finishedSuccessful)
    }
    result
  }
}