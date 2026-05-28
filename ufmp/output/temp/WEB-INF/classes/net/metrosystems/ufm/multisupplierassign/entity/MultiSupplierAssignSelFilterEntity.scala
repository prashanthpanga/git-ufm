package net.metrosystems.ufm.multisupplierassign.entity


import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import scala.collection.immutable.HashMap
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.util.UFMUtils

@serializable
case class MultiSupplierAssignSelFilterEntity (var puar: Int,
  var assortment: String,
  var artNo: String,
  var artDescription:String,
   var dcNum: String,
   var multiSuppCheck:Boolean,
   var zeroQtyCheck:Boolean
  ) {
  
  /* 
   * Get the valid articles based on artikel description, search from MD
   */
  def getArtBsdOnArtDescSearch(artDesc: String, artMD: ListBuffer[MultiSupplierAssignEntity]):  ListBuffer[MultiSupplierAssignEntity] = {
    var hmResult = ListBuffer[MultiSupplierAssignEntity]()
    /* Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /* Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele.artDesc.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
          hmResult += (ele)// add to the map
        })
      } else if (artDesc.trim().startsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")
        artMD.foreach(ele => if (ele.artDesc.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          hmResult += (ele) // add to the map
        })

      } else if (artDesc.trim().endsWith("%")) {
        var descCriteria = artDesc
        val resDescCriteria = descCriteria.replaceAll("%", "")

        artMD.foreach(ele => if (ele.artDesc.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          hmResult += (ele) // add to the map
        })

      } else {
        var descCriteria = artDesc
        artMD.foreach(ele => if (ele.artDesc.trim.equalsIgnoreCase(descCriteria.trim())) {
          hmResult += (ele) // add to the map
        })
      } // end of else 
    } // end of "artDesc" null check

    hmResult
  } //end of getArtBsdOnArtDescSearch   
  
  
  def getWhereClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
  
    
   if(artNo != null && !artNo.trim().equals("")) {
      resultQuery.append(" where  a.art_nr in (" + UFMUtils.doSplit(artNo) + ") " )
    } 
    
    
   if(dcNum != null && !dcNum.trim().equals("")) {
     if(artNo != null && !artNo.trim().equals("")) resultQuery.append("  and a.dc_nr in (" + UFMUtils.doSplit(dcNum) + ") " )
      else resultQuery.append("  where a.dc_nr in (" + UFMUtils.doSplit(dcNum) + ") " )
     } 
    resultQuery
  } //end of getWhereClause


}