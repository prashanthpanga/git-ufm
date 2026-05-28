package net.metrosystems.ufm.storequantities.entity

import java.sql.{ CallableStatement, Connection, PreparedStatement, ResultSet, SQLException }
import scala.concurrent.duration._
import akka.actor.Actor
import akka.actor.actorRef2Scala
import scala.collection.immutable.HashMap
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.base.util.DateUtil
import java.util.Date
import akka.actor.Actor
import akka.actor.actorRef2Scala
import akka.pattern.ask
import java.util.Date
import akka.util.Timeout
import akka.actor.Props
import akka.actor.UnstartedCell
import akka.actor.Stash
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.ufm.common.util.storeadlinfo.entity.PromotionInfoGlue


class VkPriceActor extends Actor {
  implicit val ec = RootApp.system.dispatcher

  def receive = {

    case task: EKVKPriceSingle => {
      val result = setVkPrice(task.params, task.sqaEntity)
      val sqaE = task.sqaEntity
      val avg = ArtVarGeb(sqaE.artNr, sqaE.varNr, sqaE.gebiNr)
      task.destination ! VKPriceResult(avg, result)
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

  def setVkPrice(params: StoreQtySelectedFilterEntity, sqaEntity: StoreQtyArticleEntity) = {
    var finishedSuccessful: Boolean = false
    val actorType: String = "VK"
    var result = (0f, 0f, 0f)
    try {
      log.debug(" VkPriceActor starting... ")
      result = setvkSalesPriceInfo(params, sqaEntity)
      finishedSuccessful = true
    } catch {
      case e: Exception =>
        log.error(" VkPriceActor() failed " ,e)
        throw e
    } finally {
      //      coordActor ! (actorType,finishedSuccessful)
    }
    result
	}

  	/*
	 * set  sales  price Info
	 */
  def setvkSalesPriceInfo(params: StoreQtySelectedFilterEntity, sqaEntity: StoreQtyArticleEntity) = {
    	 val con = RootApp.datasource.getConnection()
    //val promoPStmt = con.prepareStatement(promoPriceQry.toString())
		 //val normalPStmt = con.prepareStatement(sellPriceQry.toString())
    var stmt: CallableStatement = null
    var result = (0f, 0f, 0f)
    var vkPrice = 0f
    var vkPriceDD1 = 0f
    var vkPriceDD2 = 0f
    try {

			 /*get the sales  price */
      //stmt = con.prepareCall("{ ? = call NB003K01.NB003P05_GET_VK(?, ?, ?, ?,?,?)}")
      stmt = con.prepareCall("{ call EA313K00.GET_KOLLI_VK_PREIS(?, ?, ?, ?,?,?,?,?,? )}")
	  log.debug(" call EA313K00.GET_KOLLI_VK_PREIS(?, ?, ?, ?,?,?,?,?,? )} ") 

			 //log.debug(" sellPriceQry.toString():"+sellPriceQry.toString())
      log.debug(" promoPriceQry.toString():" + promoPriceQry.toString())

      //			 hmSQrdInf.foreach(eleArt => {

      if (sqaEntity.isPromotionActive) {
        // vk promo sell price
        var promoEntityOption = new PromotionInfoGlue().getArtListPromoInfo(params.ordDay, sqaEntity.avg, false, con).headOption
        promoEntityOption match {
          case Some(x) => vkPrice = promoEntityOption.head.promotionPrice
          case None    => vkPrice = -1
        }

        //vkPrice = getvkPromoPrice(sqaEntity.artNr, sqaEntity.varNr, sqaEntity.gebiNr, params.storeHierLfd, params.ordDay, con, promoPStmt)

        if (vkPrice == -1) {
          vkPrice = getvkSalesPrice(sqaEntity.artNr, sqaEntity.varNr, sqaEntity.salesBdl, params.storeHierLfd, sqaEntity.slHierLfd, params.ordDay, con, stmt)
		            }
        if (sqaEntity.delDay1 != null) {
          /*  promo deliver day 1  price */
          promoEntityOption = new PromotionInfoGlue().getArtListPromoInfo(sqaEntity.delDay1, sqaEntity.avg, false, con).headOption
          promoEntityOption match {
            case Some(x) => vkPriceDD1 = promoEntityOption.head.promotionPrice
            case None    => vkPriceDD1 = -1
          }
          //vkPriceDD1 = getvkPromoPrice(sqaEntity.artNr, sqaEntity.varNr, sqaEntity.gebiNr, params.storeHierLfd, sqaEntity.delDay1, con, promoPStmt)
          if (vkPriceDD1 == -1) {
            vkPriceDD1 = getvkSalesPrice(sqaEntity.artNr, sqaEntity.varNr, sqaEntity.salesBdl, params.storeHierLfd, sqaEntity.slHierLfd, sqaEntity.delDay1, con, stmt)
			            }
			            }
        if (sqaEntity.delDay2 != null) {
          /*  promo deliver day 2  price */
          promoEntityOption = new PromotionInfoGlue().getArtListPromoInfo(sqaEntity.delDay2, sqaEntity.avg, false, con).headOption
          promoEntityOption match {
            case Some(x) => vkPriceDD2 = promoEntityOption.head.promotionPrice
            case None    => vkPriceDD2 = -1
          }
          //vkPriceDD2 = getvkPromoPrice(sqaEntity.artNr, sqaEntity.varNr, sqaEntity.gebiNr, params.storeHierLfd, sqaEntity.delDay2, con, promoPStmt)
          if (vkPriceDD2 == -1) {
            vkPriceDD2 = getvkSalesPrice(sqaEntity.artNr, sqaEntity.varNr, sqaEntity.salesBdl, params.storeHierLfd, sqaEntity.slHierLfd, sqaEntity.delDay2, con, stmt)
		        	}
        }
      } else {
        //normal VK price
        vkPrice = getvkSalesPrice(sqaEntity.artNr, sqaEntity.varNr, sqaEntity.salesBdl, params.storeHierLfd, sqaEntity.slHierLfd, params.ordDay, con, stmt)

        if (sqaEntity.delDay1 != null) {
          /*  normal deliver day 1  price */
          vkPriceDD1 = getvkSalesPrice(sqaEntity.artNr, sqaEntity.varNr, sqaEntity.salesBdl, params.storeHierLfd, sqaEntity.slHierLfd, sqaEntity.delDay1, con, stmt)
        }
        if (sqaEntity.delDay2 != null) {
          /*  normal deliver day 2  price */
          vkPriceDD2 = getvkSalesPrice(sqaEntity.artNr, sqaEntity.varNr, sqaEntity.salesBdl, params.storeHierLfd, sqaEntity.slHierLfd, sqaEntity.delDay2, con, stmt)
        }
      }
      // 			 })// end of article
      result = (vkPrice, vkPriceDD1, vkPriceDD2)
    } catch {
      case sqlE: SQLException => {
				log.error("setvkSalesPriceInfo() failed:" ,sqlE)
				throw sqlE
		    	}
      case e: Exception => {
		 		log.error("setvkSalesPriceInfo() failed:" ,e)
				throw e
		    	}
	     	} finally {
	     		if (stmt != null) stmt.close()
      //if (promoPStmt != null) promoPStmt.close()
   		        if (con != null) con.close()
    } //end of finally
    result
  } // end of setvkSalesPriceInfo 	

   /**
   * To get    normal sell price Info
   */
  def getvkSalesPrice(artNr: Int, varNr: Int, gebiNr: Int, storeHierLfd: String, slHierLfd: Int, vkDate: java.util.Date = new Date(), con: Connection, stmt: CallableStatement): Float = {
		 var salesPrice = 0f
	  try {

	  	stmt.setInt(1, artNr)				//pi_art_nr    IN NUMBER
	  	stmt.setInt(2, varNr)				//pi_var       IN NUMBER
	  	stmt.setInt(3, gebiNr)              //pi_gebi_nr   IN NUMBER 
	  	stmt.setInt(4, storeHierLfd.toInt)    //pi_hier_lfd  IN NUMBER 
	  	stmt.setDate(5, DateUtil.toSqlDate(vkDate))  //pi_Stichtag  IN DATE
	    
	  	stmt.registerOutParameter(6, java.sql.Types.FLOAT)  // po_kolli_vk_preis OUT NUMBER
		  	
	  	stmt.registerOutParameter(7, java.sql.Types.INTEGER) //po_sqlcode OUT NUMBER
	  	stmt.registerOutParameter(8, java.sql.Types.VARCHAR)  //po_sqlerrm OUT VARCHAR2
	  	stmt.registerOutParameter(9, java.sql.Types.VARCHAR)   //po_module  OUT VARCHAR2 

			/* Execute the procedure call */
			stmt.execute()
      val obj = stmt.getObject(6)
      if (obj != null) salesPrice = (obj.asInstanceOf[Double]).toFloat
			else  {
        stmt.setInt(4, slHierLfd)
        stmt.execute()
        val obj = stmt.getObject(6)
        if (obj != null) salesPrice = (obj.asInstanceOf[Double]).toFloat
			}

		   // log.debug(" getvkSalesPrice => salesPrice: "+salesPrice)
		} catch {
      case e: Exception =>
        log.error(" getvkSalesPrice() falied " ,e)
			throw e
		} finally {
		}
		salesPrice
  } //end of getvkSellPrice	

 	/**
   * To get    promotion  sell price Info
   */
  /*def getvkPromoPrice(artNr: Int, varNr: Int, gebiNr: Int, storeHierLfd: String, promoDate: java.util.Date = new Date(), con: Connection, pStmt: PreparedStatement): Float = {

		 var rs: java.sql.ResultSet = null
		 var promoPrice = -1f
	  try {
		  	pStmt.setInt(1, artNr)
		  	pStmt.setInt(2, varNr)
      pStmt.setInt(3, gebiNr)
      pStmt.setDate(4, DateUtil.toSqlDate(promoDate))
      rs = pStmt.executeQuery()
      while (rs.next()) {
		     	promoPrice   = rs.getFloat("promoPrice")

      } //end of while
		} catch {
      case e: Exception =>
        log.error(" getvkPromoPrice() falied " ,e)
			throw e
		} finally {
		  if (rs != null) rs.close()
		}
		promoPrice
  } //end of getvkPromoPrice	
*/
 /*
  * Query to get the sell price 
  */
  val promoPriceQry = """
				select   nwa.vk_preis_eur as promoPrice
				from  
				nb_werb_zeitraeume  nwz
				,nb_werbungen nw
				,nb_werb_artikel nwa 
				where 1          =   1 
				and nwz.zeitr_id = nw.zeitr_id
				and nw.werb_id   = nwa.werb_id
				and nwa.art_nr   = ?
				and nwa.var      = ?
				and nwa.gebi_nr  = ?
				 and trunc(?) between trunc(zeitr_von) and trunc(zeitr_bis)
                -- and (     ( trunc(zeitr_von)  >= trunc(?) 	and   trunc(zeitr_von)  <= (trunc(?)+ 14)  )  OR ( trunc(?) between trunc(zeitr_von) and trunc(zeitr_bis)  )  ) 
	  			"""

}