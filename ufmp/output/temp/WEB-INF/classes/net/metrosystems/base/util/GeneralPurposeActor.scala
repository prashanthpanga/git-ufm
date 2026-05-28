package net.metrosystems.base.util
//import scala.actors.Actor
import net.metrosystems.base.util.UFMLogger.log
//The Actor is removed as we use Scala futures
class GeneralPurposeActor (function : ()=> Unit) { // extends Actor{ 
	def act() {
		try {
		  log.info("in General Purpose Actor")
		  function()
		} catch {
	      case e: Exception => log.error("General Purpose Actor failed:" ,e)
	    }
	}

}