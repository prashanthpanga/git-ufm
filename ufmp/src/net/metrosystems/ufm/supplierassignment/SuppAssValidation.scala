package net.metrosystems.ufm.supplierassignment

@serializable
class SuppAssValidation(parent: Option[Any]) {
  val parentScreen = if(parent.get.isInstanceOf[SAScreen]) parent.get.asInstanceOf[SAScreen] else parent.get.asInstanceOf[SupplierAssignmentScreen]
  
  
  /**
   * To check whether the given exchange filter criteria is valid or not  with combination of sgNr,artNr,artDesc and varNr
   */
  def isValidExchangeArtCriteriaString(artNr: String, artDesc: String, varNr: String, sgNr: String): StringBuffer = {
    val msg = parentScreen.getKeyVal("exchangeArtCriteriaMandatory")
    
    var sb = new StringBuffer();  
    if ((sgNr == null || sgNr.equals("")) 
        && (artNr == null || artNr.equals("")) 
        && (varNr == null || varNr.equals("")) 
        && (artDesc == null || artDesc.equals(""))) {
      sb.append(msg)
    }
    sb
  } //end of isValidAdlFilterString

  /**
   * To check whether the given exchange filter criteria is valid or not  with combination of varNr and artNr
   */
  def isValidExchangeArtVarCriteriaString(artNr: String, varNr: String, artDesc: String): StringBuffer = {
    val msg = parentScreen.getKeyVal("exchangeArtVarientCriteria")
    
    var sb = new StringBuffer();  
    if ((varNr != null && !(varNr.equals(""))) 
        && ((artNr == null || artNr.equals("")) 
        && (artDesc == null || artDesc.equals("")))) {
      sb.append(msg)
    }
    sb
  }//end of isValidAdlFilterString 	

}