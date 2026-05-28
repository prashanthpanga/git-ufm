package net.metrosystems.ufm.orderschema.osdefinition.entity

import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.util.UFMUtils

@serializable
case class OSDefinitionFilterEntity(var puar: Int, var validFrom: Date,
                                    var groupId: Int, var groupName: String, var defId: Int, 
                                    var defName: String, var defValidFrom:String, var defValidTill: String, var rowId:Int) {

  var _noHolidayShift:Boolean=false
  var artNrs  = ""
  var artDecs = ""
  var varNrs  = ""
  
  def noHolidayShift = _noHolidayShift
  def noHolidayShift_=(isCheck : Boolean): Unit = {
    _noHolidayShift = isCheck
  }

  /* To get the where clause based on the selected filter values */
  def getArtSearchWhereClause: StringBuffer = {
    var sb = new StringBuffer("")

    if (isArticleFilterSelected()) {
      /* Article number criteria verification */
      if (artNrs != null && artNrs.trim().length() > 0) {
        if (artNrs.contains("=") || artNrs.contains("<") || artNrs.contains(">")) {
          sb.append(" and art.art_nr " + artNrs.trim())
        } else {
          sb.append(" and to_Char(art.art_nr) IN (" + UFMUtils.doSplit(artNrs) + ")")
        }
      }//end of art no check

      if (artDecs != null && artDecs.trim().length() > 0) {
        /* Article description criteria verification */
        sb.append(" and to_Char(art.art_bez) LIKE '" + artDecs + "'")
      }//end of art desc check

      if (varNrs != null && varNrs.trim().length() > 0) {
        /* Article var number criteria verification */
    	  if (varNrs.contains("=") || varNrs.contains("<") || varNrs.contains(">")) {
          sb.append(" and art.var " + varNrs.trim())
        } else {
          sb.append(" and to_Char(art.var) IN (" + UFMUtils.doSplit(varNrs) + ")")
        }
      }//end of var no check.
    }//end of filter selection check.

    sb
  } //end of getWhereClause	

  def isArticleFilterSelected(): Boolean = {
    if (artNrs.trim.length() > 0 || artDecs.trim.length() > 0 || varNrs.trim.length() > 0) true else false
  }
  
  def isCurrentDate:Boolean = DateUtil.isCurrentDate(validFrom) 
}//end of entity class.