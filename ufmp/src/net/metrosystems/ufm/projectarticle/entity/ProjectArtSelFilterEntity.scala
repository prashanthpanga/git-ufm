package net.metrosystems.ufm.projectarticle.entity

import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.web.RootAppConstants
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.user.UserRole
import net.metrosystems.ufm.common.masterdata.EksgVo

@serializable
case class ProjectArtSelFilterEntity(var puar: Int,
									  var proName: String,
									  var sgNr:String,
									  var artNos: String,
									  var artDesc: String, 
                    var intradayType: String,
									  var proId:Long = 0
                    ) {

  var userID = ""
  var userRole = 0
  var resPuars: List[EksgVo] = null
  var proNameWthStatus = ""
  
  //Navigation from AA to OS and back 
  var artNo = 0
  var varNo = 0
  var gebiNo = 0

  
  def getWhereClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
    
    sgNr = checkSpecialCahracters(sgNr)
     if (sgNr == null || sgNr.trim.equals("")) {
      resultQuery.append(" ")
    } else if (sgNr.contains("=") || sgNr.contains("<") || sgNr.contains(">")) {
      resultQuery.append(" AND art.sg_nummer  " + sgNr.trim())
    } else if (sgNr.contains("%")) {
      resultQuery.append(" AND art.sg_nummer LIKE '" + sgNr);
      resultQuery.append("'");
    } else {
      resultQuery.append(" AND art.sg_nummer IN( " + UFMUtils.doSplit(sgNr) + ")")
    }
    
    artNos = checkSpecialCahracters(artNos)
     if (artNos == null || artNos.trim.equals("")) {
      resultQuery.append(" ")
    } else if (artNos.contains("=") || artNos.contains("<") || artNos.contains(">")) {
      resultQuery.append(" AND pa.art_nr  " + artNos.trim())
    } else if (artNos.contains("%")) {
      resultQuery.append(" AND pa.art_nr LIKE '" + artNos);
      resultQuery.append("'");
    } else {
      resultQuery.append(" AND pa.art_nr IN( " + UFMUtils.doSplit(artNos) + ")")
    }
    
    if(artDesc != null && !artDesc.trim.equals("")){
      resultQuery.append(" AND UPPER(art.art_bez) LIKE '" + artDesc.toUpperCase()+"'")
    }
    

    resultQuery
  } //end of getWhereClause
  
   def checkSpecialCahracters(artNrs:String)={
    var result = artNrs
    if(artNrs!=null && (artNrs.contains(";")||artNrs.contains(",")||artNrs.contains(" "))){
      result = artNrs.replaceAll("[<>=%]","");      
    }
    result
  }//end of checkSpecialCahracters
  

} //end of ProjectSelFilterEntity
