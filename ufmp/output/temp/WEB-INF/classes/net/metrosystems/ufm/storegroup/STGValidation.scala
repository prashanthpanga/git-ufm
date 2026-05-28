package net.metrosystems.ufm.storegroup

import net.metrosystems.ufm.vkpricemaintenance.entity.VKPMFilterEntity
import net.metrosystems.ufm.storegroup.entity.STGFilterEntity

@serializable
class STGValidation(parent: STGScreen) {
  
      /**
   * To check whether the given PUAR is valid or not  
   */
   def isValidFilterCriteria(fltrEnty: STGFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if ((fltrEnty.puar == 0 || fltrEnty.puar.toString().trim().equals(""))){
      sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    } else sb = null
    sb
  } //end of isValidPuarCriteria

  /**
   * To check whether the given additional filter criteria is valid or not
   */

  def isValidAdlCriteriaString(criteria: String): Boolean = {
    var isNum = true
    val wordsArray = criteria.split("[ ,;]+")
    for (word <- wordsArray) try { word.toInt } catch { case e: Throwable => { isNum = false } }
    isNum

  }

  /**
   * To check whether the given additional filter criteria is valid or not
   * for
   */

  def isValidAdlFilterCriteria(vkpmEntity: VKPMFilterEntity): StringBuffer = {
    var sb: StringBuffer = null

    if (vkpmEntity.artNo != null && !(vkpmEntity.artNo.trim.equals("")) && !isValidAdlCriteriaString(vkpmEntity.artNo)) {

      sb = new StringBuffer(parent.getKeyVal("adlCriteriaIsNotValid"))
    } else if (vkpmEntity.artDesc != null && !(vkpmEntity.artDesc.trim().equals("")) && !isValidAdlCriteriaString(vkpmEntity.artDesc)) {

      sb = new StringBuffer(parent.getKeyVal("adlCriteriaIsNotValid"))
    }

    sb

  }

  /**
   * to check given Store Group Name is valid or not
   *
   */

  def isValidStoreGroupName(stGrpName:String): StringBuffer = {
    var sb: StringBuffer = null
    if(stGrpName !=null || stGrpName.equals("")){
    sb = new StringBuffer(parent.getKeyVal(""))
    }
    sb
  }

}