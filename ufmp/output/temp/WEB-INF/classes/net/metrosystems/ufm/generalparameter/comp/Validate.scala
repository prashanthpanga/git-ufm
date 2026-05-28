package net.metrosystems.ufm.generalparameter.comp

import scala.annotation.serializable
import scala.collection.mutable.{ HashMap, ListBuffer }
import org.apache.wicket.validation.Validatable
import org.apache.wicket.validation.validator.EmailAddressValidator
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.generalparameter.GeneralParameter
import net.metrosystems.ufm.generalparameter.entity.{ PuarCutOffTimeEntity, PuarchaseAreaEntity, PurchaseAreaTabGlue, SalesLineEntity, SteeringParamEntity, SteeringParamTabGlue }
import java.util.Calendar
import java.util.Date
import org.joda.time.DateTime
import net.metrosystems.ufm.generalparameter.entity.PuarchaseAreaEntity
import org.apache.wicket.validation.validator.StringValidator

@serializable
class Validate(parent: GeneralParameter) {

  /* Create the glue instance to interact with DB*/
  val stpGlue = new SteeringParamTabGlue()
  val ZERO = 0

  /**
   * To check whether the given correction lead time BBXDOrder is valid input or not
   */
  def isValidCLTimeBBXDOrder(lt: String): StringBuffer = {
    var sb = new StringBuffer()
    val msg = parent.getKeyVal("correctionLeadtimeGTZero")
    if (lt == null || lt.trim().equals("") || lt.contains(".") || lt.contains(",")) {
      sb.append(msg)
    } else {
      try { lt.toInt } catch { case e: Throwable => { sb.append(msg) } }
    }
    sb
  } //end of isValidCorrLeadtimeBBXDOrder

  /**
   * To check whether the given correction lead time BBXDOrder is <= 0
   */
  def isValidCorrLeadtimeBBXDOrder(lt: Int): StringBuffer = {
    var sb = new StringBuffer()
    val msg = parent.getKeyVal("correctionLeadtimeGTZero")
    try { lt.toInt } catch { case e: Throwable => { sb.append(msg) } }
    if (lt > 0) sb.append(msg)
    sb
  } //end of isValidCorrLeadtimeBBXDOrder
 /**
   * To check whether the given orderCommentField string max lines=8 & max char=1000
   */
  def isValidOrderCommentField(lt: String): StringBuffer = {
    var sb = new StringBuffer()
    val msg = parent.getKeyVal("orderCommentField")+parent.getKeyVal("orderCommentErrorMsg")
    try { lt } catch { case e: Throwable => { sb.append(msg) } }
    if(lt!=null){
      if (lt.split("\n").length > 8 || lt.replaceAll("\n", "").replaceAll("\r", "").length()>1000) sb.append(msg)
    }
   
    sb
  } //end of isValidOrderCommentField
   /**
   * To check whether the given orderCommentFieldForForeign string max lines=8 & max char=1000
   */
  def isValidOrderCommentFieldForForeign(lt: String): StringBuffer = {
    var sb = new StringBuffer()
    val msg = parent.getKeyVal("orderCommentFieldForForeign")+parent.getKeyVal("orderCommentErrorMsg")
    try { lt } catch { case e: Throwable => { sb.append(msg) } }
   if(lt!=null){
     if (lt.split("\n").length > 8 || lt.replaceAll("\n", "").replaceAll("\r", "").length()>1000) sb.append(msg)
   }
    sb
  } //end of isValidOrderCommentFieldForForeign

  /**
   * To validate the given time by taking the given time string
   */
  def isValidTime(time: String): StringBuffer = {
    log.debug("..........." + time)
    var sb = new StringBuffer()
    val msg = parent.getKeyVal("validTimeFormat")
    
    (time != null && !(time.trim().equals(""))) match {
      case true  => {
        if (!time.contains(":")) {
          sb.append(msg)
        } else {
          val arrStr = time.split(":")
          for (ele <- arrStr) {
            if (ele.length() != 2) { sb.append(msg) }
            else {
              try { ele.toInt } catch { case e: Throwable => { sb.append(msg) } }
            }
          } //end of for
        }

        (sb.length() == 0) match {
          case true => {
            try {
              val arrStr = time.split(":")
              val hrs = arrStr(0).toInt;  val min = arrStr(1).toInt
              if (hrs < 0 || hrs > 23) sb.append(msg)
              else if (min < 0 || min > 59) sb.append(msg)
            } catch { case e: Throwable => { sb.append(msg) } }
          }
          case false => /* Do nothing */
        }//end of length check.
      } 
      case false => /* Do nothing */
    }
    sb
  } //end of isValidTime

  /**
   * To validate the given list of e-mails in a string
   * which are separated by semicolon(;)
   */
  def isValidEmailID(emailIds: String): StringBuffer = {
    try {
      var isValid = true
      var sb = new StringBuffer(parent.getKeyVal("followingEMailsNotValid"))
      if (emailIds != null && !(emailIds.trim().equals(""))) {
        var eIds = emailIds.split(";")
        eIds.foreach(ele => {
          if (ele != null && !(ele.trim().equals(""))) {
            var v = new Validatable[String](ele.trim());
            EmailAddressValidator.getInstance().validate(v);
            if (!v.isValid) {
              isValid = false
              sb.append(ele.trim() + " ")
            }
          } //end of existence check.				
        })
      } //end of null check.			
      if (isValid) sb.delete(0, sb.length()) else sb
    } catch {
      case e: Throwable => throw e
    }
  } //end of isValidEmailID

  /**
   * To validate the given list of asstCodes in a string
   * which are separated by semicolon(;)
   */
  def isValidAsstCode4Store(asstCode: String): StringBuffer = {
	  try {
		  var isValid = true
				  var sb = new StringBuffer(parent.getKeyVal("followingAsstCodeNotValid"))
		  if (asstCode != null && !(asstCode.trim().equals(""))) {
			  var eIds = asstCode.split(",")
					  eIds.foreach(ele => {
						  if (ele != null && !(ele.trim().equals(""))&& isValid) {

							  isValid = ele.matches("[a-zA-Z0-9]*")

									  if (!isValid) {
										  isValid = false
												  sb.append(ele.trim() + " ")
									  }
						  } //end of existence check.				
					  })
		  } //end of null check.			
		  if (isValid) sb.delete(0, sb.length()) else sb
	  } catch {
	  case e: Throwable => throw e
	  }
  } //end of isValidAsstCode4Store
  
  
   /**
   * To validate the full sortext in a string
   * which are separated by (-)
   */
  def isValidFullsorttextlanguage(sorttext: String): StringBuffer = {
    try {
      var isValid = true
          var sb = new StringBuffer(parent.getKeyVal("followingSortTextNotValid"))
      if (sorttext != null && !(sorttext.trim().equals(""))) {
        var eIds = sorttext.split("-")
            if(eIds(0)!=null && !(eIds(0).trim().equals(""))&& isValid){
              var v = new Validatable[String](eIds(0).trim());
              StringValidator.lengthBetween(1, 5).validate(v)
            }
            for(i<-1 to 2){
              if (eIds(i) != null && !(eIds(i).trim().equals(""))&& isValid) {
                
                isValid = (eIds(i).matches("([0-9]+)$"))
                

                    if (!isValid) {
                      isValid = false
                          sb.append(eIds(i).trim() + " ")
                    }
              } //end of existence check.       
      }
        for(i<-3 until eIds.length){
              if (eIds(i) != null && !(eIds(i).trim().equals(""))&& isValid) {
                
                isValid = (eIds(i).matches("([1-9]|1[0-9]|20)"))
                

                    if (!isValid) {
                      isValid = false
                          sb.append(eIds(i).trim() + " ")
                    }
              } //end of existence check.       
      }
            
      } //end of null check.      
      if (isValid) sb.delete(0, sb.length()) else sb
    } catch {
    case e: Throwable => throw e
    }
  } //end of isValidAsstCode4Store

  /**
   * To validate the shrinkage stoc correction type in a string
   * which are separated by (-)
   */
  def isValidStocTypeCheck(stocType: String): StringBuffer = {
    try {
      var isValid = true
          var sb = new StringBuffer(parent.getKeyVal("followingShrinkageStocTypetNotValid"))
      if (stocType != null && !(stocType.trim().equals(""))) {
        var eIds = stocType.split(",")
            
     
        for(i<-0 until eIds.length){
              if (eIds(i) != null && !(eIds(i).trim().equals(""))&& isValid) {
                
                isValid = (eIds(i).matches("([0-9]|[1-9][0-9])"))
                

                    if (!isValid) {
                      isValid = false
                          sb.append(eIds(i).trim() + " ")
                    }
              } //end of existence check.       
      }
            
      } //end of null check.      
      if (isValid) sb.delete(0, sb.length()) else sb
    } catch {
    case e: Throwable => throw e
    }
  } //end of isValidAsstCode4Store
  
  /**
   * To validate the shirinkage price correction type in a string
   * which are separated by (-)
   */
  def isValidPriceTypeCheck(priceType: String): StringBuffer = {
    try {
      var isValid = true
          var sb = new StringBuffer(parent.getKeyVal("followingShrinkagePriceTypeNotValid"))
      if (priceType != null && !(priceType.trim().equals(""))) {
        var eIds = priceType.split(",")
            
     
        for(i<-0 until eIds.length){
              if (eIds(i) != null && !(eIds(i).trim().equals(""))&& isValid) {
                
                isValid = (eIds(i).matches("([0-9]|[1-9][0-9])"))
                

                    if (!isValid) {
                      isValid = false
                          sb.append(eIds(i).trim() + " ")
                    }
              } //end of existence check.       
      }
            
      } //end of null check.      
      if (isValid) sb.delete(0, sb.length()) else sb
    } catch {
    case e: Throwable => throw e
    }
  } //end of isValidAsstCode4Store

  /**
   * To validate the PUAR and its cutoff times.
   */
  def isValidPUARs(liPuar: ListBuffer[PuarchaseAreaEntity]): StringBuffer = {
    var sbCotCheck = new StringBuffer()
    try {
      var stpEntity = stpGlue.loadSteeringParam
      for (puarEle <- liPuar) {
        //if(puarEle.getChangeType == StateChangeType.ADD || puarEle.getChangeType == StateChangeType.UPDATE) {
        var sbpuar = isValidPUAR(puarEle, stpEntity)
        if (sbpuar.length() > 0) sbCotCheck.append(sbpuar)
        //}
      }
    } catch {
      case e: Throwable => throw e
    } //end of try

    sbCotCheck
  } //end of isValidPUARCutoffTimes^

  /**
   * To validate the PUAR and its cutoff times.
   */
  
   def isValidCTs(liPuar: ListBuffer[PuarchaseAreaEntity]): StringBuffer = {
    var sbCotCheck = new StringBuffer()
    try {
      for (puarEle <- liPuar) {
        if (liPuar!=null&&liPuar!=None&&puarEle.isChaildAdded() || puarEle.isChaildUpdated()) {
          
          var maxCot1 = ""
          var minCot2 = ""
          var maxCot2=""
          var maxCot1_sso = ""
          var minCot2_sso =  ""
          var maxCot2_sso=""  
          var sso_startTime=""
          var sso_endTime=""
          
          val liCh = puarEle.cutOffTimes

          for (cutOffEle <- liCh) {
            
            //defect-id 43664
            if(cutOffEle._sl != 0 && ((cutOffEle._store == None) || (cutOffEle._store.asInstanceOf[Option[String]].getOrElse("") == ""))){
             sso_startTime = cutOffEle._selfServiceStartTime.asInstanceOf[Option[String]].getOrElse("")
             sso_endTime = cutOffEle._selfServiceEndTime.asInstanceOf[Option[String]].getOrElse("")
            }
            
            if(cutOffEle._selfServiceEnabledStore){
              val cot1_sso = cutOffEle._cutOffTime1
              val cot2_sso = cutOffEle._cutOffTime2.asInstanceOf[Option[String]].getOrElse("")
              
              if (cot1_sso != null && !(cot1_sso.trim().equals(""))) {
              if (maxCot1_sso != null && !(maxCot1_sso.trim().equals(""))) {
                val hr1 = cot1_sso.split(":")(0).toInt
                val min1 = cot1_sso.split(":")(1).toInt

                val maxHr1 = maxCot1_sso.split(":")(0).toInt
                val maxMinute1 = maxCot1_sso.split(":")(1).toInt

                if (hr1 > maxHr1) {
                  maxCot1_sso = cot1_sso
                } else if (hr1 == maxHr1) {
                  if (min1 > maxMinute1) maxCot1_sso = cot1_sso
                }
              } else {
                maxCot1_sso = cot1_sso
              }
            }
              
              if (cot2_sso != null && !(cot2_sso.trim().equals(""))) {
              if (minCot2_sso != null && !(minCot2_sso.trim().equals(""))) {
                val hr2 = cot2_sso.split(":")(0).toInt
                val min2 = cot2_sso.split(":")(1).toInt

                val minHr2 = minCot2_sso.split(":")(0).toInt
                val minMinute2 = minCot2_sso.split(":")(1).toInt

                if (hr2 < minHr2) {
                  minCot2_sso = cot2_sso
                } else if (hr2 == minHr2) {
                  if (min2 < minMinute2) minCot2_sso = cot2_sso
                }
              }
                else {
                  minCot2_sso = cot2_sso
                }
              
            
              if (maxCot2_sso != null && !(maxCot2_sso.trim().equals(""))) {
                val hr3 = cot2_sso.split(":")(0).toInt
                val max3 = cot2_sso.split(":")(1).toInt

                val maxHr3 = maxCot2_sso.split(":")(0).toInt
                val maxMinute3 = maxCot2_sso.split(":")(1).toInt

                if (hr3 > maxHr3) {
                  maxCot2_sso = cot2_sso
                } else if (hr3 == maxHr3) {
                  if (max3 > maxMinute3) maxCot2_sso = cot2_sso
                }
              }
               else {
                maxCot2_sso = cot2_sso
              }
            }
            }//defect-id 43664
            
            
            val cot1 = cutOffEle._cutOffTime1
            val cot2 = cutOffEle._cutOffTime2.asInstanceOf[Option[String]].getOrElse("")

            if (cot1 != null && !(cot1.trim().equals(""))) {
              if (maxCot1 != null && !(maxCot1.trim().equals(""))) {
                val hr1 = cot1.split(":")(0).toInt
                val min1 = cot1.split(":")(1).toInt

                val maxHr1 = maxCot1.split(":")(0).toInt
                val maxMinute1 = maxCot1.split(":")(1).toInt

                if (hr1 > maxHr1) {
                  maxCot1 = cot1
                } else if (hr1 == maxHr1) {
                  if (min1 > maxMinute1) maxCot1 = cot1
                }
              } else {
                maxCot1 = cot1
              }
            }
            

            if (cot2 != null && !(cot2.trim().equals(""))) {
              if (minCot2 != null && !(minCot2.trim().equals(""))) {
                val hr2 = cot2.split(":")(0).toInt
                val min2 = cot2.split(":")(1).toInt

                val minHr2 = minCot2.split(":")(0).toInt
                val minMinute2 = minCot2.split(":")(1).toInt

                if (hr2 < minHr2) {
                  minCot2 = cot2
                } else if (hr2 == minHr2) {
                  if (min2 < minMinute2) minCot2 = cot2
                }
              }
                else {
                  minCot2 = cot2
                }
              
            
              if (maxCot2 != null && !(maxCot2.trim().equals(""))) {
                val hr3 = cot2.split(":")(0).toInt
                val max3 = cot2.split(":")(1).toInt

                val maxHr3 = maxCot2.split(":")(0).toInt
                val maxMinute3 = maxCot2.split(":")(1).toInt

                if (hr3 > maxHr3) {
                  maxCot2 = cot2
                } else if (hr3 == maxHr3) {
                  if (max3 > maxMinute3) maxCot2 = cot2
                }
              }
               else {
                maxCot2 = cot2
              }
            }
          
            

          }
          
          log.debug("Calculated -  maxCot1: " + maxCot1 + " minCot2: " + minCot2+"maxCot2:"+maxCot2);
          log.debug("Calculated -  maxCot1_sso: " + maxCot1_sso + " minCot2_sso: " + minCot2_sso+"maxCot2_sso:"+maxCot2_sso);
          
          
          for (cutOffEle <- (liCh.filter(_.getChangeType != StateChangeType.NONE).filter(_.getChangeType != StateChangeType.DELETE))) {

            var validCot1 = true; var validCot2 = true
            var validOT1 = true; var validOT2 = true

            var validSDA = true;
            var validport = true;

            if (cutOffEle._cutOffTime1 == null || cutOffEle._cutOffTime1.trim().equals("")) {
              val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
              sbCotCheck.append(" " + parent.getKeyValue("puarCT1MandatoryWitSL", params))
              validCot1 = false
            }

            if (isValidTime(cutOffEle._cutOffTime1).length() > 0) {
              val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
              sbCotCheck.append(" " + parent.getKeyValue("puarCT1WitSL", params))
              validCot1 = false
            } //end of cot1 validation				

            if (isValidTime(cutOffEle._cutOffTime2.asInstanceOf[Option[String]].getOrElse("")).length() > 0) {
              val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
              sbCotCheck.append(" " + parent.getKeyValue("puarCT2WitSL", params))
              validCot2 = false
            } //end of cot2 validation

            if (validCot1 && validCot2 && cutOffEle._cutOffTime2 != None) {
              var sbPeriod = isValidCutoffPeriod(cutOffEle._cutOffTime1, cutOffEle._cutOffTime2.asInstanceOf[Option[String]].get)
              if (sbPeriod.length() > 0) {
                val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                sbCotCheck.append(" " + parent.getKeyValue("puarForSL", params))
                sbCotCheck.append(sbPeriod.toString())
              }
            }

            if (cutOffEle._selfServiceStartTime != None) {
              if (isValidTime(cutOffEle._selfServiceStartTime.asInstanceOf[Option[String]].get).length() > 0) {
                val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                sbCotCheck.append(" " + parent.getKeyValue("puarOT1WitSL", params))
                validOT1 = false
              }
            }
            if (cutOffEle._selfServiceEndTime != None) {
              if (isValidTime(cutOffEle._selfServiceEndTime.asInstanceOf[Option[String]].get).length() > 0) {
                val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                sbCotCheck.append(" " + parent.getKeyValue("puarOT2WitSL", params))
                validOT2 = false
              }
            }

            //validate order times
            if (cutOffEle.store == None && cutOffEle.selfServiceEnabledStore) {
              //do checks only for SL record
              if (cutOffEle._selfServiceStartTime == None) {
                val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                sbCotCheck.append(" " + parent.getKeyValue("puarOT1WitSL", params))
                validOT1 = false
              }
              if (cutOffEle._selfServiceEndTime == None) {
                val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                sbCotCheck.append(" " + parent.getKeyValue("puarOT2WitSL", params))
                validOT2 = false
              }

              if (validOT1 && validOT2) {
                if (isValidTime(cutOffEle._selfServiceStartTime.asInstanceOf[Option[String]].get).length() > 0) {
                  val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                  sbCotCheck.append(" " + parent.getKeyValue("puarOT1WitSL", params))
                  validOT1 = false
                }

                if (isValidTime(cutOffEle._selfServiceEndTime.asInstanceOf[Option[String]].get).length() > 0) {
                  val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                  sbCotCheck.append(" " + parent.getKeyValue("puarOT2WitSL", params))
                  validOT2 = false
                }

                if (validOT1 && validOT2 && cutOffEle._selfServiceEndTime != None) {
                  var sbPeriod = isValidOrderPeriod(maxCot1_sso, minCot2_sso,sso_startTime ,sso_endTime )
                  if (sbPeriod.length() > 0) {
                    val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                    sbCotCheck.append(" " + parent.getKeyValue("puarForSL", params))
                    sbCotCheck.append(sbPeriod.toString())
                  }
                }
              }
            }

            //defect-id 43664
             if (cutOffEle.store != None && cutOffEle.selfServiceEnabledStore) {
                 if (validOT1 && validOT2 ) {
                  var sbPeriod = isValidOrderPeriod(maxCot1_sso, minCot2_sso,sso_startTime ,sso_endTime )
                  if (sbPeriod.length() > 0) {
                    val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                    sbCotCheck.append(" " + parent.getKeyValue("puarForSL", params))
                    sbCotCheck.append(sbPeriod.toString())
                  }
                }
               }//defect-id 43664
               
            
            if (cutOffEle.store == None) {

              if (cutOffEle._stockdeallocationForCOT1 != None) {
                if (isValidTime(cutOffEle._stockdeallocationForCOT1.asInstanceOf[Option[String]].get).length() > 0) {
                  val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                  sbCotCheck.append(" " + parent.getKeyValue("puarSDA1WitSL", params))
                  validSDA = false
                }
              }

              if (cutOffEle._stockdeallocationForCOT2PRED != None) {
                if (isValidTime(cutOffEle._stockdeallocationForCOT2PRED.asInstanceOf[Option[String]].get).length() > 0) {
                  val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                  sbCotCheck.append(" " + parent.getKeyValue("puarSDA2WitSL", params))
                  validSDA = false
                }
              }

              if (cutOffEle._stockdeallocationForCOT1 == None && cutOffEle._stockdeallocationForCOT2PRED != None) {
                val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                sbCotCheck.append(" " + parent.getKeyValue("puarSDA1WitSL", params))
                validSDA = false
              }

              if (validSDA && cutOffEle._stockdeallocationForCOT1 != None && cutOffEle._stockdeallocationForCOT2PRED != None) {
                var sbPeriod = isValidStockDeallocationPeriod(maxCot1, minCot2, cutOffEle._stockdeallocationForCOT1.asInstanceOf[Option[String]].get, cutOffEle._stockdeallocationForCOT2PRED.asInstanceOf[Option[String]].get)
                if (sbPeriod.length() > 0) {
                  val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                  //sbCotCheck.append(" " + parent.getKeyValue("sda2MustGreaterThansda1", params))
                  sbCotCheck.append(sbPeriod.toString())
                }
              }

              if (validSDA && cutOffEle._stockdeallocationForCOT1 != None && cutOffEle._stockdeallocationForCOT2PRED == None) {
                var sbPeriod = isValidStockDeallocationStartPeriod(maxCot1, minCot2, cutOffEle._stockdeallocationForCOT1.asInstanceOf[Option[String]].get)
                if (sbPeriod.length() > 0) {
                  val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                  //sbCotCheck.append(" " + parent.getKeyValue("sda2MustGreaterThansda1", params))
                  sbCotCheck.append(sbPeriod.toString())
                }

              }
            }
            /* validation for the port times */
            if (cutOffEle._store == None && (cutOffEle._port1 == None || cutOffEle._port2 == None) && puarEle._id != None) {
              val res = stpGlue.checkPortValues(puarEle._id.get)
              if (cutOffEle._port2 == None) {
                if (res._1) {
                  val params = HashMap("puar" -> (puarEle.puar + ""))
                  sbCotCheck.append(" " + parent.getKeyValue("puarPort1NotMaintained", params))
                  validport = false
                }
              }

              if (cutOffEle._port2 == None) {
                if (res._2) {
                  val params = HashMap("puar" -> (puarEle.puar + ""))
                  sbCotCheck.append(" " + parent.getKeyValue("puarPort2NotMaintained", params))
                  validport = false
                }
              }
            } 
            if (cutOffEle._port1 != None) {
              if (isValidTime(cutOffEle._port1.asInstanceOf[Option[String]].get).length() > 0) {
                val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                sbCotCheck.append(" " + parent.getKeyValue("puarPortTime1WitSL", params))
                validport = false
              }

            } 
            if (cutOffEle._port2 != None) {
              if (isValidTime(cutOffEle._port2.asInstanceOf[Option[String]].get).length() > 0) {
                val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))
                sbCotCheck.append(" " + parent.getKeyValue("puarPortTime1WitSL", params))
                validport = false
              }
            } 
            if (validport && cutOffEle._port1 != None) {
              var sbPeriod = isValidPortTime1(maxCot1, maxCot2, cutOffEle._port1.asInstanceOf[Option[String]].get, cutOffEle._port2.asInstanceOf[Option[String]].getOrElse(""))
              if (sbPeriod.length() > 0) {
                val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))

                sbCotCheck.append(sbPeriod.toString())
              }
            } 
            if (validport && cutOffEle._port2 != None) {
              var sbPeriod = isValidPortTime2(maxCot1, maxCot2, cutOffEle._port1.asInstanceOf[Option[String]].getOrElse(""), cutOffEle._port2.asInstanceOf[Option[String]].getOrElse(""))
              if (sbPeriod.length() > 0) {
                val params = HashMap("puar" -> (puarEle.puar + ""), "sl" -> (cutOffEle.sl + ""))

                sbCotCheck.append(sbPeriod.toString())
              }
            }

            /* end of port time validation*/

          } //end of cutoff time for.
        } //end of add/change check for chaild.			  
      } //end of puar for.							
    } catch {
      case e: Throwable => throw e
    } //end of try

    sbCotCheck
  } //end of isValidPUARCutoffTimes^

  /* To validate the new puar, which is created by using input dialog */
  def isValidPUAR(puarEntity: PuarchaseAreaEntity, stpEntity: SteeringParamEntity): StringBuffer = {
    var sb = new StringBuffer()

    var sopt = puarEntity.stockOrderPerlTime
    var cpsupp = puarEntity.copyPeriodSupplier
    var qtyVals = puarEntity.quantityValues

    /* Demand 112776 copy Supplier period -ass */
    if (sopt > 999 || (cpsupp < 1 || cpsupp > 90) ||
      (qtyVals != 0 && qtyVals != 1 && qtyVals != 2)) {
      sb.append(" " + parent.getKeyValue("invalidPuar", HashMap("puar" -> (puarEntity.puar + ""))))
    } else {
      /* Check for artlevel and dclevel deselection */
      if (!stpEntity.isArtLevelSelected() && !stpEntity.isDCLevelSelected()) {
        if (ZERO.compare(puarEntity.quantityValues) == -1) {
          sb.append(" " + parent.getKeyValue("quantityValuesCanNotBeActivate", HashMap("puar" -> (puarEntity.puar + ""))))
        }
      } //end of deselection check.
    } //end of check.

    /* Check for SL cutoff time record, if not show error msg */
    if (puarEntity.cutOffTimes.size == 0) {
      sb.append(" " + parent.getKeyValue("slCutTimeRecordRequiredForPuar", HashMap("puar" -> (puarEntity.puar + ""))))
    } else {
      var isSLEntryExists = false
      for (chEle <- puarEntity.cutOffTimes) { if (chEle.store == None) isSLEntryExists = true } //end of for.						
      if (!isSLEntryExists) sb.append(" " + parent.getKeyValue("slCutTimeRecordRequiredForPuar", HashMap("puar" -> (puarEntity.puar + ""))))
    } //end if

    sb
  } //end of isValidPUAR

  /* To validate the new cutoff time, which is created by using input dialog */
  def isValidCutofftime(cutOffEle: PuarCutOffTimeEntity): StringBuffer = {
    var sb = new StringBuffer()

    if (isValidTime(cutOffEle._cutOffTime1).length() > 0) {
      sb.append(cutOffEle._cutOffTime1 + "=>" + parent.getKeyVal("validTimeFormat"))
    } //end of cot1 validation				

    val ct2 = cutOffEle._cutOffTime2.asInstanceOf[Option[String]].getOrElse("")
    if (sb.length == 0 && isValidTime(ct2).length() > 0) {
      sb.append(ct2 + "=>" + parent.getKeyVal("validTimeFormat"))
    } //end of cot2 validation		

    if (sb.length == 0 && cutOffEle._cutOffTime2 != null && cutOffEle._cutOffTime2 != None) {
      var sbPeriod = isValidCutoffPeriod(cutOffEle._cutOffTime1, cutOffEle._cutOffTime2.asInstanceOf[Option[String]].get)
      if (sbPeriod.length() > 0) {
        sb.append(sbPeriod.toString())
      }
    }

    sb
  } //end of isValidCutofftime

  /**
   * To validate the given time by taking the given time string
   */
  def isValidCutoffPeriod(time1: String, time2: String): StringBuffer = {
    var sb = new StringBuffer()

    if (time1 != null && !(time1.trim().equals(""))
      && time2 != null && !(time2.trim().equals(""))) {
      val hr1 = time1.split(":")(0).toInt
      val min1 = time1.split(":")(1).toInt

      val hr2 = time2.split(":")(0).toInt
      val min2 = time2.split(":")(1).toInt

      if (hr1 > hr2) {
        sb.append(" " + parent.getKeyVal("ct2MustGraterThanCT1"))
      } else if (hr1 == hr2) {
        if (min1 > min2) sb.append(" " + parent.getKeyVal("ct2MustGraterThanCT1"))
      }
    } //end of null check.

    sb
  } //end of isValidCutoffPeriod
  
  
  
  
  
  /*End of deallocation period validation*/
  
  
  //***validation for the stock deallocation times .***//
  def isValidStockDeallocationPeriod(maxCot1: String, minCot2: String,sda1:String,sda2:String):StringBuffer={
    var sb = new StringBuffer()
          
    if (maxCot1 != null && !(maxCot1.trim().equals(""))&& minCot2 != null && !(minCot2.trim().equals(""))&& 
        sda1 != null && !(sda1.trim().equals("")) && sda2 != null && !(sda2.trim().equals("")))
    {
      var sda1_hr = sda1.split(":")(0).toInt
      var sda1_min = sda1.split(":")(1).toInt
      
      val sda2_hr = sda2.split(":")(0).toInt
      val sda2_min = sda2.split(":")(1).toInt
      
      var cot1_hr = maxCot1.split(":")(0).toInt
      var cot1_min = maxCot1.split(":")(1).toInt
      
      var cot2_hr = minCot2.split(":")(0).toInt
      var cot2_min = minCot2.split(":")(1).toInt
      
      //add 30 minutes to maxCot1 in order to wait for store exports to finish
      var dt = DateTime.now.withHourOfDay(cot1_hr).withMinuteOfHour(cot1_min).plusMinutes(30)
      cot1_hr = dt.getHourOfDay()
      cot1_min = dt.getMinuteOfHour()
      var dtct2 = DateTime.now.withHourOfDay(cot2_hr).withMinuteOfHour(cot2_min).plusMinutes(30)
      cot2_hr = dtct2.getHourOfDay()
      cot2_min = dtct2.getMinuteOfHour()
      if (sda1_hr > sda2_hr) {
        sb.append(" " + parent.getKeyVal("sda1MustLesserThansda2"))
      } else if (sda1_hr == sda2_hr) {
        if (sda1_min >= sda2_min) sb.append(" " + parent.getKeyVal("sda2MustGreaterThansda1"))
      }
      if (sda1_hr < cot1_hr) {
        sb.append(" " + parent.getKeyVal("sda1MustGraterThanCT1"))
      } else if (sda1_hr == cot1_hr) {
        if (sda1_min < cot1_min) sb.append(" " + parent.getKeyVal("sda1MustGraterThanCT1"))
      }
      
      if (sda2_hr < cot2_hr) {
        sb.append(" " + parent.getKeyVal("sda2MustGraterThanOT2"))
      } else if (sda2_hr == cot2_hr) {
        if (sda2_min < cot2_min) sb.append(" " + parent.getKeyVal("sda2MustGraterThanOT2"))
      }
    }
    
    sb
    }
 /*End of deallocation period validation*/
  
  
  
  def isValidStockDeallocationStartPeriod(maxCot1: String, minCot2: String,sda1:String):StringBuffer={
    var sb = new StringBuffer()
     
   if (maxCot1 != null && !(maxCot1.trim().equals(""))&& minCot2 != null && !(minCot2.trim().equals(""))&& 
        sda1 != null && !(sda1.trim().equals("")))
    {
      var sda1_hr = sda1.split(":")(0).toInt
      var sda1_min = sda1.split(":")(1).toInt
      
      
      
      var cot1_hr = maxCot1.split(":")(0).toInt
      var cot1_min = maxCot1.split(":")(1).toInt
      
      val cot2_hr = minCot2.split(":")(0).toInt
      val cot2_min = minCot2.split(":")(1).toInt
      
      //add 30 minutes to maxCot1 in order to wait for store exports to finish
      var dt = DateTime.now.withHourOfDay(cot1_hr).withMinuteOfHour(cot1_min).plusMinutes(30)
      cot1_hr = dt.getHourOfDay()
      cot1_min = dt.getMinuteOfHour()
     if (sda1_hr < cot1_hr) {
        sb.append(" " + parent.getKeyVal("sda1MustGraterThanCT1"))
      } else if (sda1_hr == cot1_hr) {
        if (sda1_min < cot1_min) sb.append(" " + parent.getKeyVal("sda1MustGraterThanCT1"))
      }
      
    }
   
    sb
    }
  
  
  /**
   * To validate the given time by taking the given time string
   */
  def isValidOrderPeriod(maxCot1: String, minCot2: String, ot1: String, ot2: String): StringBuffer = {
    var sb = new StringBuffer()

    if (maxCot1 != null && !(maxCot1.trim().equals(""))
      && minCot2 != null && !(minCot2.trim().equals("")) && 
      ot1 != null && !(ot1.trim().equals(""))
      && ot2 != null && !(ot2.trim().equals(""))) {
      var cot1_hr = maxCot1.split(":")(0).toInt
      var cot1_min = maxCot1.split(":")(1).toInt
      
      val cot2_hr = minCot2.split(":")(0).toInt
      val cot2_min = minCot2.split(":")(1).toInt
      
      val ot1_hr = ot1.split(":")(0).toInt
      val ot1_min = ot1.split(":")(1).toInt
      
      val ot2_hr = ot2.split(":")(0).toInt
      val ot2_min = ot2.split(":")(1).toInt
      
      //add 30 minutes to maxCot1 in order to wait for store exports to finish
      var dt = DateTime.now.withHourOfDay(cot1_hr).withMinuteOfHour(cot1_min).plusMinutes(30)
      cot1_hr = dt.getHourOfDay()
      cot1_min = dt.getMinuteOfHour()

      if (ot1_hr > ot2_hr) {
        sb.append(" " + parent.getKeyVal("ot2MustGraterThanOT1"))
      } else if (ot1_hr == ot2_hr) {
        if (ot1_min > ot2_min) sb.append(" " + parent.getKeyVal("ot2MustGraterThanOT1"))
      }
      
      if (ot1_hr < cot1_hr) {
        sb.append(" " + parent.getKeyVal("ot1MustGraterThanCT1"))
      } else if (ot1_hr == cot1_hr) {
        if (ot1_min < cot1_min) sb.append(" " + parent.getKeyVal("ot1MustGraterThanCT1"))
      }
      
      if (ot2_hr > cot2_hr) {
        sb.append(" " + parent.getKeyVal("ct2MustGraterThanOT2"))
      } else if (ot2_hr == cot2_hr) {
        if (ot2_min > cot2_min) sb.append(" " + parent.getKeyVal("ct2MustGraterThanOT2"))
      }
    } //end of null check.

    sb
  } //end of isValidCutoffPeriod

  def isValidPortTime1(maxCot1: String, maxCot2: String, port1: String, port2: String): StringBuffer = {
    var sb = new StringBuffer()

    if (maxCot1 != null && !(maxCot1.trim().equals("")) && maxCot2 != null && !(maxCot2.trim().equals("")) &&
      port1 != null && !(port1.trim().equals(""))) {
      var port1_hr = port1.split(":")(0).toInt
      var port1_min = port1.split(":")(1).toInt

      var cot1_hr = maxCot1.split(":")(0).toInt
      var cot1_min = maxCot1.split(":")(1).toInt

      var cot2_hr = maxCot2.split(":")(0).toInt
      var cot2_min = maxCot2.split(":")(1).toInt

      if (port1_hr == cot1_hr && port1_min == cot1_min) {
        sb.append(" " + parent.getKeyVal("port1MustbegreaterthanCT1"))
      }

      if (port1_hr < cot1_hr) {
        sb.append(" " + parent.getKeyVal("port1MustbegreaterthanCT1"))
      } else if (port1_hr == cot1_hr) {
        if (port1_min < cot1_min) sb.append(" " + parent.getKeyVal("port1MustbegreaterthanCT1"))
      }

      if (port2 != null && port2.size > 0) {
        val port2_hr = port2.split(":")(0).toInt
        val port2_min = port2.split(":")(1).toInt
        if (port1_hr > port2_hr) {
          sb.append(" " + parent.getKeyVal("port22MustGreaterThanport1"))
        } else if (port1_hr == port2_hr) {
          if (port1_min >= port2_min) sb.append(" " + parent.getKeyVal("port22MustGreaterThanport1"))
        }
      }
    }

    sb
  }

  //***validation for the port2 times .***//
  def isValidPortTime2(maxCot1: String, maxCot2: String, port1: String, port2: String): StringBuffer = {
    var sb = new StringBuffer()

    if (maxCot1 != null && !(maxCot1.trim().equals("")) && maxCot2 != null && !(maxCot2.trim().equals(""))
      && port2 != null && !(port2.trim().equals(""))) {

      val port2_hr = port2.split(":")(0).toInt
      val port2_min = port2.split(":")(1).toInt

      var cot1_hr = maxCot1.split(":")(0).toInt
      var cot1_min = maxCot1.split(":")(1).toInt

      var cot2_hr = maxCot2.split(":")(0).toInt
      var cot2_min = maxCot2.split(":")(1).toInt

      if (port2_hr == cot2_hr && port2_min == cot2_min) {
        sb.append(" " + parent.getKeyVal("port2MustbegreaterthanCT2"))
      }

      if (port2_hr < cot2_hr) {
        sb.append(" " + parent.getKeyVal("port2MustbegreaterthanCT2"))
      } else if (port2_hr == cot2_hr) {
        if (port2_min < cot2_min) sb.append(" " + parent.getKeyVal("port2MustbegreaterthanCT2"))
      }
     
    }

    sb
  }
 
  /**
   * To check whether the given deselection of orderday staturday is possible or not.
   * If any dependent order schemas are exists, it will not allow to de-select it.
   */
  def checkOrderdaySaturdayValue(editEntity: SteeringParamEntity, dbEntity: SteeringParamEntity): StringBuffer = {
    var sb = new StringBuffer
    if (editEntity.satIsOrderDay != dbEntity.satIsOrderDay) {
      if (!editEntity.satIsOrderDay) {
        /* User tries to de-select the Saturday - Dispoday */
        val count = stpGlue.countOrderSchemeHierarchyLeadtimeWeekFor(editEntity.ORDERDAY_SATURDAY, 1)
        if (count > 0) {
          val params = HashMap("count" -> (count + ""))
          sb.append(parent.getKeyValue("satODCannotDeSelect", params))
        }
      }
    }
    sb
  } //end of checkOrderdaySaturdayValue

  /**
   * To check whether the given deselection of orderday sunday is possible or not.
   * If any dependent order schemas are exists, it will not allow to de-select it.
   */
  def checkOrderdaySundayValue(editEntity: SteeringParamEntity, dbEntity: SteeringParamEntity): StringBuffer = {
    var sb = new StringBuffer
    if (editEntity.sunIsOrderDay != dbEntity.sunIsOrderDay) {
      if (!editEntity.sunIsOrderDay) {
        /* User tries to de-select the Sunday - Dispoday */
        val count = stpGlue.countOrderSchemeHierarchyLeadtimeWeekFor(editEntity.ORDERDAY_SUNDAY, 1)
        if (count > 0) {
          val params = HashMap("count" -> (count + ""))
          sb.append(parent.getKeyValue("sunODCannotDeSelect", params))
        }
      }
    }
    sb
  } //end of checkOrderdaySaturdayValue

  /**
   * If article and DC checkbox are unchecked the parameter for 'quantity value' on  PUAR level must be all zero.
   * If not error message 'Automatic supplier assignment can only be deactivated if parameter 'quantity value' is set
   * to zero for all PUARs'/'Automatische Lieferantenvorbelegung kann nur deaktiviert werden, wenn die 'Mengenvorbelegung' fur alle EKSG's Null ist'  should be raised.
   */
  def chekArtAndDCLevelSelection(stpEntity: SteeringParamEntity, puarGlue: PurchaseAreaTabGlue): StringBuffer = {
    var sb = new StringBuffer
    var isValid = true
    if (!stpEntity.isArtLevelSelected() && !stpEntity.isDCLevelSelected()) {
      var allPuarQtyValues = puarGlue.getAllQuantityValues()
      allPuarQtyValues.foreach(ele => { if (ZERO.compare(ele) == -1) isValid = false })
      if (!isValid) sb.append(parent.getKeyVal("stParamArticleDCDeselection"))
    } //end of deselection check
    sb
  } //end of checkOrderdaySaturdayValue
  
  /**
   * To check for SLs validations.
   */
  def isValidSLDefinitions(lb: ListBuffer[SalesLineEntity]): StringBuffer = {
    var sb = new StringBuffer()

    //nedd to be removed
  /*  var groupByIsActive = lb.groupBy(_.isActive)
    for ((isActive, eachList) <- groupByIsActive) {
      if (!isActive && eachList.size >= 2) {
        var groupByIsMGLSLs = eachList.groupBy(_.isMGLSalesLine)
        for ((isMGLSLs, eachMGLSLList) <- groupByIsMGLSLs) {
          if (sb.length == 0 && !isMGLSLs && eachMGLSLList.size >= 2) {
            sb.append(" " + parent.getKeyVal("noSLANDMGLSLCheck"))
          }
        }
      }
    }*/
    (sb.length() == 0) match {
      case true => {
        var groupByIsActiveList = lb.groupBy(_.isActive)
        for ((isActive, eachList) <- groupByIsActiveList) {
          if (sb.length == 0 && !isActive && eachList.size == lb.size) {
            sb.append(" " + parent.getKeyVal("noSLANDMGLSLCheck"))
          }
          /*// need to be removed
          if (sb.length == 0 && isActive && eachList.size >= 2) {
            sb.append(" " + parent.getKeyVal("noSLANDMGLSLCheck"))
          }*/

          if (isActive && eachList.size > 0 && eachList.filter(_.isMGLSalesLine).size>0)
            sb.append(" " + parent.getKeyVal("anActiveSLCannotbeMGLSL"))
        }//end of for.

        var groupByIsMGLSLs = lb.groupBy(_.isMGLSalesLine)
        for ((isMGLSalesLine, eachList) <- groupByIsMGLSLs) {
          if (sb.length == 0 && !isMGLSalesLine && eachList.size == lb.size) {
            sb.append(" " + parent.getKeyVal("noSLANDMGLSLCheck"))
          }

          if (sb.length == 0 && isMGLSalesLine && eachList.size >= 2) sb.append(" " + parent.getKeyVal("onlyOneSLCanbeDefined"))

          if (isMGLSalesLine) {
            for (ele <- eachList) {
              if (sb.length == 0 && ele.pseudoStore != None) {
                val params = HashMap("sl" -> (ele.id + ""))
                sb.append(" " + parent.getKeyValue("mglSLCannotHavePseudoStore", params))
              }
            }
          }

        } //end of for.	
      }
      case false => /* Do nothing */
    }

    sb
  } //end of isValidCorrLeadtimeBBXDOrder
}//end class