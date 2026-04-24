package net.metrosystems.ufm.orderschema.osdefinition

import java.util.Date
import scala.annotation.serializable
import scala.math.abs
import org.apache.wicket.ajax.AjaxRequestTarget
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.orderschema.entity.OSStoreEntity
import net.metrosystems.ufm.orderschema.osdefinition.entity.OSDefinitionFilterEntity
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.orderschema.entity.OSGroupEntity

@serializable
class OSDetailsValidation(parent: OSDetailsScreen) {

  def bbxdLeadTime = abs(RootApp.bbxdLeadTime.toInt)

  /**
   * To check whether the given additional filter criteria is valid or not
   * for
   */
  def isValidAdlFilterCriteria(osgfEnty: OSDefinitionFilterEntity): StringBuffer = {
//    var sb = new StringBuffer()    
//    if(new Date().compareTo(osgfEnty.validFrom) > 0) { sb.append(getKeyVal("invalidValidFromDate")) }        
//    sb
    var sb = new StringBuffer()
    val validFrom = osgfEnty.validFrom
  if(validFrom != null && DateUtil.isSameDay(validFrom, DateUtil.getCurrentDate())) {
      //do nothing
    } else if (validFrom == null || validFrom.compareTo(new Date) < 0) { 
      sb.append(parent.getKeyVal("osValidFromMandatory"))
    }
    sb
  } //end of isValidAdlFilterCriteria  

        
     /* Check Whether PUAR is valid or not */
   /* sb = isValidPuarCriteria(osgfEnty)
    if (sb.length > 0) sb*/

   /**
   * To check whether the given PUAR is valid or not  
   */
   def isValidPuarCriteria(osgfEnty: OSDefinitionFilterEntity): StringBuffer = {
   var sb:  StringBuffer = null
    if ((osgfEnty.puar == 0 || osgfEnty.puar.toString().trim().equals(""))){
      sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    } else sb 
    sb
  } //end of isValidPuarCriteria

  def isValidDefintion(stEnty: OSStoreEntity, mode: String, target: AjaxRequestTarget): StringBuffer = {
    var sb = new StringBuffer()

    val lt1 = stEnty.LT1; val lt2 = stEnty.LT2;
    if(lt1 == None || lt1.get < bbxdLeadTime ) sb.append(parent.getKeyVal("osDefLeadTime1Mandatory"))
    if(lt1 != None && lt2 != None && lt1.get >= lt2.get) sb.append(parent.getKeyVal("osDefLT1GraterThanLT2"))
    
    if((stEnty.lieferzeit1_Mo != None && stEnty.lieferzeit1_Mo.get < bbxdLeadTime) || (stEnty.lieferzeit1_Di != None && stEnty.lieferzeit1_Di.get < bbxdLeadTime) ||
       (stEnty.lieferzeit1_Mi != None && stEnty.lieferzeit1_Mi.get < bbxdLeadTime) || (stEnty.lieferzeit1_Do != None && stEnty.lieferzeit1_Do.get < bbxdLeadTime) ||
       (stEnty.lieferzeit1_Fr != None && stEnty.lieferzeit1_Fr.get < bbxdLeadTime) || (stEnty.lieferzeit1_Sa != None && stEnty.lieferzeit1_Sa.get < bbxdLeadTime) ||
       (stEnty.lieferzeit1_So != None && stEnty.lieferzeit1_So.get < bbxdLeadTime) || 
       (stEnty.lieferzeit2_Mo != None && stEnty.lieferzeit2_Mo.get < bbxdLeadTime) || (stEnty.lieferzeit2_Di != None && stEnty.lieferzeit2_Di.get < bbxdLeadTime) ||
       (stEnty.lieferzeit2_Mi != None && stEnty.lieferzeit2_Mi.get < bbxdLeadTime) || (stEnty.lieferzeit2_Do != None && stEnty.lieferzeit2_Do.get < bbxdLeadTime) ||
       (stEnty.lieferzeit2_Fr != None && stEnty.lieferzeit2_Fr.get < bbxdLeadTime) || (stEnty.lieferzeit2_Sa != None && stEnty.lieferzeit2_Sa.get < bbxdLeadTime) ||
       (stEnty.lieferzeit2_So != None && stEnty.lieferzeit2_So.get < bbxdLeadTime))
      sb.append(parent.getKeyVal("osDefExLTGraterThanBBXDLeadTime"))    

    if (sb.length() <= 0) {
      if ((stEnty.lieferzeit1_Mo != None && !stEnty.bestelltag_Mo) || (stEnty.lieferzeit2_Mo != None && !stEnty.zweitelief_Mo) ||
          (stEnty.lieferzeit1_Di != None && !stEnty.bestelltag_Di) || (stEnty.lieferzeit2_Di != None && !stEnty.zweitelief_Di) ||
          (stEnty.lieferzeit1_Mi != None && !stEnty.bestelltag_Mi) || (stEnty.lieferzeit2_Mi != None && !stEnty.zweitelief_Mi) ||
          (stEnty.lieferzeit1_Mi != None && !stEnty.bestelltag_Mi) || (stEnty.lieferzeit2_Mi != None && !stEnty.zweitelief_Mi) ||
          (stEnty.lieferzeit1_Do != None && !stEnty.bestelltag_Do) || (stEnty.lieferzeit2_Do != None && !stEnty.zweitelief_Do) ||
          (stEnty.lieferzeit1_Fr != None && !stEnty.bestelltag_Fr) || (stEnty.lieferzeit2_Fr != None && !stEnty.zweitelief_Fr) ||
          (stEnty.lieferzeit1_Sa != None && !stEnty.bestelltag_Sa) || (stEnty.lieferzeit2_Sa != None && !stEnty.zweitelief_Sa) ||
          (stEnty.lieferzeit1_So != None && !stEnty.bestelltag_So) || (stEnty.lieferzeit2_So != None && !stEnty.zweitelief_So))
        sb.append(parent.getKeyVal("osDefLTSelDayRequired"))
    }//end of length check.
      
    if (sb.length() <= 0) {
      if (stEnty.bestelltag_Mo && stEnty.zweitelief_Mo && stEnty.lieferzeit1_Mo != None && stEnty.lieferzeit2_Mo != None) {
        if (stEnty.lieferzeit1_Mo.get >= stEnty.lieferzeit2_Mo.get) sb.append(parent.getKeyVal("osDefExLT1GraterThanExLT2"))}
      if (stEnty.bestelltag_Di && stEnty.zweitelief_Di && sb.length() <= 0 && stEnty.lieferzeit1_Di != None && stEnty.lieferzeit2_Di != None) {
        if (stEnty.lieferzeit1_Di.get >= stEnty.lieferzeit2_Di.get) sb.append(parent.getKeyVal("osDefExLT1GraterThanExLT2"))}
      if (stEnty.bestelltag_Mi && stEnty.zweitelief_Mi && sb.length() <= 0 && stEnty.lieferzeit1_Mi != None && stEnty.lieferzeit2_Mi != None) {
        if (stEnty.lieferzeit1_Mi.get >= stEnty.lieferzeit2_Mi.get) sb.append(parent.getKeyVal("osDefExLT1GraterThanExLT2"))}
      if (stEnty.bestelltag_Do && stEnty.zweitelief_Do && sb.length() <= 0 && stEnty.lieferzeit1_Do != None && stEnty.lieferzeit2_Do != None) {
        if (stEnty.lieferzeit1_Do.get >= stEnty.lieferzeit2_Do.get) sb.append(parent.getKeyVal("osDefExLT1GraterThanExLT2"))}
      if (stEnty.bestelltag_Fr && stEnty.zweitelief_Fr && sb.length() <= 0 && stEnty.lieferzeit1_Fr != None && stEnty.lieferzeit2_Fr != None) {
        if (stEnty.lieferzeit1_Fr.get >= stEnty.lieferzeit2_Fr.get) sb.append(parent.getKeyVal("osDefExLT1GraterThanExLT2"))}
      if (stEnty.bestelltag_Sa && stEnty.zweitelief_Sa && sb.length() <= 0 && stEnty.lieferzeit1_Sa != None && stEnty.lieferzeit2_Sa != None) {
        if (stEnty.lieferzeit1_Sa.get >= stEnty.lieferzeit2_Sa.get) sb.append(parent.getKeyVal("osDefExLT1GraterThanExLT2"))}
      if (stEnty.bestelltag_So && stEnty.zweitelief_So && sb.length() <= 0 && stEnty.lieferzeit1_So != None && stEnty.lieferzeit2_So != None) {
        if (stEnty.lieferzeit1_So.get >= stEnty.lieferzeit2_So.get) sb.append(parent.getKeyVal("osDefExLT1GraterThanExLT2"))}
    }//end of length check.
    
    /*
      Got the confirmation form the customer that the ex.leat time might be higher or lower  
     if(lt1 != None && sb.length() <= 0) {
      if(stEnty.bestelltag_Mo && stEnty.lieferzeit1_Mo != None && stEnty.lieferzeit1_Mo.get < lt1.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.bestelltag_Di && stEnty.lieferzeit1_Di != None && stEnty.lieferzeit1_Di.get < lt1.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.bestelltag_Mi && stEnty.lieferzeit1_Mi != None && stEnty.lieferzeit1_Mi.get < lt1.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.bestelltag_Do && stEnty.lieferzeit1_Do != None && stEnty.lieferzeit1_Do.get < lt1.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.bestelltag_Fr && stEnty.lieferzeit1_Fr != None && stEnty.lieferzeit1_Fr.get < lt1.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.bestelltag_Sa && stEnty.lieferzeit1_Sa != None && stEnty.lieferzeit1_Sa.get < lt1.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.bestelltag_So && stEnty.lieferzeit1_So != None && stEnty.lieferzeit1_So.get < lt1.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))       
    }//end of lt1 none check.
    
    
    if(lt2 != None && sb.length() <= 0) {
      if(stEnty.zweitelief_Mo && stEnty.lieferzeit2_Mo != None && stEnty.lieferzeit2_Mo.get < lt2.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.zweitelief_Di && stEnty.lieferzeit2_Di != None && stEnty.lieferzeit2_Di.get < lt2.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.zweitelief_Mi && stEnty.lieferzeit2_Mi != None && stEnty.lieferzeit2_Mi.get < lt2.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.zweitelief_Do && stEnty.lieferzeit2_Do != None && stEnty.lieferzeit2_Do.get < lt2.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.zweitelief_Fr && stEnty.lieferzeit2_Fr != None && stEnty.lieferzeit2_Fr.get < lt2.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.zweitelief_Sa && stEnty.lieferzeit2_Sa != None && stEnty.lieferzeit2_Sa.get < lt2.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
      if(stEnty.zweitelief_So && stEnty.lieferzeit2_So != None && stEnty.lieferzeit2_So.get < lt2.get && sb.length() <= 0) 
        sb.append(getKeyVal("osDefExLTShouldNotLessThanLT"))
    }//end of lt1 none check.*/    
    
    sb
  } //end of isValidDefintion 
  
  /**
   * To know whether the store empty record exists or not, only one records is allowed. 
   */
  def isVLRecordExists(osgEnty: OSGroupEntity) : Boolean = {
    var result = false
    if(osgEnty.getSelectedDef() != None) {
      val osdEnty = osgEnty.getSelectedDef().get
      result = osdEnty.osStores.filter(_.bkz == None).size > 0       
    }
    result
  }//end of isVLRecordExists
}//end class