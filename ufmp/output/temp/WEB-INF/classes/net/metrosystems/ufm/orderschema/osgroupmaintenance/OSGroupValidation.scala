package net.metrosystems.ufm.orderschema.osgroupmaintenance

import scala.annotation.serializable
import scala.collection.mutable.HashMap
import net.metrosystems.base.util.DateUtil
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.orderschema.entity.{OSGroupDefEntity, OSGroupEntity}
import net.metrosystems.ufm.orderschema.osgroupmaintenance.comp.OSGroupFilterEntity
import java.util.Date

@serializable
class OSGroupValidation(parent: OSGroupScreen) {
  
  lazy val articleMD   = RootApp.proxyMD.getArticleInfoMap()
  val ADD_MODE = "ADD"; val EDIT_MODE = "EDIT";
  var MAX_DATE:java.util.Date =DateUtil.infiniteUtilDate
  
  /**
   * To check whether the given additional filter criteria is valid or not
   * for
   */
  def isValidAdlFilterCriteria(osgfEnty: OSGroupFilterEntity): StringBuffer = {  
    var sb = new StringBuffer()
    val validFrom = osgfEnty.validFrom
   
     /* Check Whether PUAR is valid or not */
    sb = isValidPuarCriteria(osgfEnty)
    if (sb.length > 0) sb
      else if(validFrom != null && DateUtil.isSameDay(validFrom, DateUtil.getCurrentDate())) {
      //do nothing
    } else if (validFrom == null || validFrom.compareTo(new Date) < 0) { 
      sb.append(parent.getKeyVal("osValidFromMandatory"))
    }
    sb
  } //end of isValidAdlFilterCriteria   
  
    /**
   * To check whether the given PUAR is valid or not  
   */
   def isValidPuarCriteria(osgfEnty: OSGroupFilterEntity): StringBuffer = {
   var sb = new StringBuffer()
    if ((osgfEnty.puar == 0 || osgfEnty.puar.toString().trim().equals(""))){
      sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    } else sb 
    sb
  } //end of isValidPuarCriteria  

  def isValidDefValidFrom(osgDefEnty: OSGroupDefEntity, osg: OSGroupEntity, mode: String): StringBuffer = {
    var sb = new StringBuffer()
    val validFrom = osgDefEnty.validFrom
    val validTill = osgDefEnty.validTill
    if (validFrom == null) {
      sb.append(parent.getKeyVal("osGroupDefValidFromMandatory"))
      //QC 17708 changed from >= to >
    } else if(validFrom != null && validTill != null && validFrom.compareTo(validTill) > 0) {
      sb.append(parent.getKeyVal("osgDefValidFromMustGraterThanValidTill"))
    } else if(validTill != null && MAX_DATE.compareTo(validTill) < 0){
      sb.append(parent.getKeyVal("osgDefValidTillMustLessThanMaxDate"))
    } else if(validFrom != null && MAX_DATE.compareTo(validFrom) < 0) {
      sb.append(parent.getKeyVal("osgDefValidFromMustLessThanMaxDate"))
    }
    else {
      mode match {
        case ADD_MODE => {
          /* Given valid from date must be later than or equal to the current date */        
          if (validFrom.compareTo(DateUtil.getCurrentDate()) < 0) sb.append(parent.getKeyVal("osGroupDefValidFromNotValid"))
          
          /* Given valid from date, should not match with existing def valid from date */
          osg.lbDefs.foreach(existingDef => {
            if (DateUtil.isSameDay(existingDef.validFrom, validFrom)) sb.append(parent.getKeyVal("osGroupDefValidFromAlreadyExists"))
          })
        }
        case EDIT_MODE => { /* Do edit specific validations if any*/ }
        case _ => { /* Not supported mode */ } 
      }
    }
    sb
  }//end of isValidDefValidFrom

  
  /**
   * Checks for consecutive dates. If gaps exists between two date definitions
   */
  def isConsecutiveOSDefDate(osg: OSGroupEntity): StringBuffer = {
    var sb = new StringBuffer()
    val lbDefs = osg.lbDefs
    
    lbDefs.sortBy(_.validFrom)
    if (osg.lbDefs.size > 1) {
      val msgHead = parent.getKeyVal("osDefConsecutiveDates")
      var msgBody = new StringBuffer()
      osg.lbDefs.foreach(osdef => {
        val currIndex = lbDefs.indexOf(osdef)
        if (currIndex < (lbDefs.size - 1)) {
          val validTill = if (osdef.validTill == null) DateUtil.infiniteUtilDate else osdef.validTill
          if (DateUtil.isConsequenceExists(validTill, lbDefs(currIndex + 1).validFrom) == false) {
             msgBody.append("(" + DateUtil.df.format(validTill) + " - " + DateUtil.df.format(lbDefs(currIndex + 1).validFrom) + ")  " )
          }
        }
      })
      if(msgBody.length() > 0) sb.append(msgHead + msgBody) 
    } //end of size check. 

    sb
  } //end of isConsequenceExists
  
  
  def isArticlePeriodValid(osgdEnty: OSGroupDefEntity):StringBuffer = {
    var sb = new StringBuffer()
    val osDefValidTill = if(Option(osgdEnty.validTill)==None) DateUtil.infiniteUtilDate else osgdEnty.validTill
    val osArticles = osgdEnty.osArticles
    for(osArt<-osArticles; if(sb.length() == 0)) {
     var artID = new ArtVarGeb(osArt.art_no, osArt.varnr, osArt.gebi_nr)
     if(articleMD.get(artID) != None) {// && osgdEnty.validTill != null       
       val mdArt = articleMD.get(artID).get
       if((osDefValidTill.compareTo(mdArt.fromDate) >= 0 && osDefValidTill.compareTo(mdArt.toDate) < 0) || (osDefValidTill.compareTo(mdArt.fromDate) <= 0)) {         
         val params = HashMap("fromdt" -> (mdArt.fromDate + ""),  "todt" -> (mdArt.toDate + ""))	
	     sb.append(parent.getKeyValue("osArticleValidityNotInDefValidity", params))			    			      	
       }
     }//end of existence in MD Check. 
    }
    sb
  }
}//end class