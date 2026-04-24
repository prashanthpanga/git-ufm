//package net.metrosystems.ufm.storequantities.entity
//import scala.actors.Actor
//import scala.actors.Actor._
//import scala.collection.mutable.HashMap
//import net.metrosystems.ufm.common.calc.ArtVarGeb
//import net.metrosystems.base.util.UFMLogger.log
//
//class EkVkPriceMainActor (params: StoreQtySelectedFilterEntity,hmSQrdInf: HashMap[ArtVarGeb, StoreQtyArticleEntity]) extends Actor {
//	def act() {
//	  
//	  val blnUseMultiConn = params.useMultiConn
//	  val noOfRecPerConn  = params.noOfRecordPerConn
//	  log.info(" ...EkVkPriceMainActor=> blnUseMultiConn["+blnUseMultiConn+"] ;noOfRecPerConn["+noOfRecPerConn+"]")
//	  
//	  if (blnUseMultiConn) {
//	        log.info("Using Multi Connection ....")
//	        val hmGroupedSize = hmSQrdInf.grouped(noOfRecPerConn).toList.size * 2
//	       
//		    if(hmSQrdInf.size > 0) {
//			  hmSQrdInf.grouped(noOfRecPerConn).toList.foreach(ele => {
//			  log.info( " vk_ek Size of List :"+ele.size)
//		      val ekActor = new EkPriceActor(self, params, ele) 
//		      val vkActor = new VkPriceActor(self, params, ele)
//			  
//			  // now start both actors 
//			  ekActor.start()
//			  vkActor.start()
//			  })
//		    } 
//	           log.info("No Of Actors Started ...."+hmGroupedSize)
//		      for (i <- 1 to hmGroupedSize) {
//		        log.info("waiting for message no."+i+" of "+hmGroupedSize)
//		        self.receive {
//		            case (who :String, ret : Boolean) => {
//		              log.info("Message received Who: "+who + " Value: "+ret) 
//		            }
//		        	case msg => log.info("Received unknown message: "+msg)
//		        }
//		      }	        
//	        
//			  log.info("finished EkVkPriceMainActor.act()")	  
//			  
//	  } else {
//	         
//	          log.info("Using Normal  Process....")
//	         
//		  	  log.info("starting EkVkPriceMainActor.act()")
//			  // now create two actors. 
//			  // One for EK and one for VK price retrievement
//		      val ekActor = new EkPriceActor(self, params, hmSQrdInf) 
//		      val vkActor = new VkPriceActor(self, params, hmSQrdInf)
//			  
//			  // now start both actors 
//			  ekActor.start()
//			  vkActor.start()
//		      
//		      //waiting for the replies of both actors (EK and VK)
//			  //we started 2 actors therefore we will wait for 2 messages 
//			  //ATTENTION: receive will block the further processing  
//			  // resulting in an infinite wait if no messages return
//			  // But as the message from the actors will be sent in the finally clause, 
//			  // a message should be ensured to be sent even if an error occurs
//		      for (i <- 1 to 2) {
//		        log.info("waiting for message no."+i+" of 2...")
//		        self.receive {
//		            case (who :String, ret : Boolean) => {
//		              log.info("Message received Who: "+who + " Value: "+ret) 
//		            }
//		        	case msg => log.info("Received unknown message: "+msg)
//		        }
//		      }
//			  log.info("finished EkVkPriceMainActor.act()")	    
//	    
//	  }
//	  
//	  
//	}
//}