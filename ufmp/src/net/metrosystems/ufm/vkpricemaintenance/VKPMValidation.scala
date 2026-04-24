package net.metrosystems.ufm.vkpricemaintenance

import net.metrosystems.ufm.vkpricemaintenance.entity.VKPMFilterEntity

@serializable
class VKPMValidation(parent: VKPMScreen) {

  /**
   * To check whether the given additional filter criteria is valid or not
   */

  def isValidAdlCriteria(criteria: String): Boolean = {
    var result = true
    val wordsArray = criteria.split("[ ,;]+")
    for (word <- wordsArray) try { word.toInt } catch { case e: Throwable => { result = false } }
    result

  }

  /**
   * To check whether the given additional filter criteria is valid or not
   * for
   */

  def isValidAdlFilterCriteria(vkpmEntity: VKPMFilterEntity): StringBuffer = {
    var sb: StringBuffer = null
    if ((vkpmEntity.puar == 0 || vkpmEntity.puar.toString().trim().equals(""))) {
      sb = new StringBuffer(parent.getKeyVal("puarMustSel"))
    } else if (vkpmEntity.artNo != null && !(vkpmEntity.artNo.trim().equals(""))) {
      if (!isValidAdlCriteria(vkpmEntity.artNo)) sb = new StringBuffer(parent.getKeyVal("artCriteriaIsNotValid"))
    } else if(vkpmEntity.sgNo != null && !(vkpmEntity.sgNo.trim().equals(""))){
      if (!isValidAdlCriteria(vkpmEntity.sgNo)) sb = new StringBuffer(parent.getKeyVal("artCriteriaIsNotValid")) 
    }
    else
      sb = null
    sb
  }

}