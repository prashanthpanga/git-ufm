package net.metrosystems.ufm.storequantities.entity

import java.util.Date
import scala.annotation.serializable
import scala.collection.mutable.ArrayBuffer
import net.metrosystems.base.util.DateUtil.getQueryDate
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.util.UFMUtils
import scala.collection.JavaConversions.{ bufferAsJavaList, collectionAsScalaIterable }
import net.metrosystems.base.web.RootAppConstants

@serializable
case class StoreQtySelectedFilterEntity(

    var savedFilter: String,
    var sl: String,

    var puar: String,
    var sid: String,
    var sgNr: String,
    var artNr: String,
    var subSysNr: String,
    var artDesc: String,
    var dcNr: String, // list of dcNr
    var merGroupId: String,
    var ordDay: Date,
    var storeHierLfd: String = "0",
    var ordCutOffTime: String = "0",
    var flowType: String,
    var articleList: String,
    var commSupp: String,
    var promo: String,
    var _dcList: ArrayBuffer[String] = ArrayBuffer[String](), //  DC list
    var cot: String,
    var isExactcot: Boolean,
    var futureOrderDay: String,
    var mandArticles: String=""
    
  ) {

  //  var cut2:String=null
  var isOrd: Boolean = false
  var storeMultiSplit =false
  var _blockArtList:String=""
 // var _merGroupId: String =""
  /* Getter and Setter methods for ordNr */	
    def blockArtList = _blockArtList
	def blockArtList_=(str: String): Unit = {
		_blockArtList = str
	}
   
  private var loggedInUsrID = ""
  private var projVlXdId = -1
  private var _cutOffTime1 = ""
  private var _cutOffTime2 = ""
    
  private var _releaseStatus1 = false
  private var _releaseStatus2 = false

  private var _releaseTime1 = ""
  private var _releaseTime2 = ""
  
  //private  var _useMultiConn         = false
  //private  var _noOfRecordPerConn    = 300

  /* To get the where clause based on the selected filter values */
  def getWhereClause(): StringBuffer = {
    var resultQuery = new StringBuffer()

    /*
					 * puar is given
					 */

    (puar != null && !puar.equals("")) match {
      case true => resultQuery.append(" and ze.eksg = ? ")
      case _    => resultQuery.append(" OR ? = NULL ") // Criteria will not contribute to the search, It is only here to ensure that the bind variable is used.

    }

    /*
					 * sl given
					 */

    (sl != null && !sl.equals("")) match {
      case true => resultQuery.append(" and zv.hier_lfd = ? ")
      case _    => resultQuery.append(" OR ? = NULL ")
    }

    /*
					 * storeHierLfd given
					 */
    (storeHierLfd != null && !storeHierLfd.equals("")) match {
      case true => resultQuery.append(" and  zb.hier_lfd   = ? ")
      case _    => resultQuery.append(" OR ? = NULL ")

    }

    /*
					 * ordDaye given
					 */

    (ordDay != null) match {
      case true => resultQuery.append(" AND  trunc(zb.bestell_dat)  = trunc( ? ) ")
      case _    => resultQuery.append(" OR ? = NULL ")
    }

    /*
					 * list of DcNr
					 */
    /* 
	    (dcNr != null && !dcNr.trim().equals("")) match {
	      case true => resultQuery.append(" and mnad.lief_nr   in ( ? ) " )
	      case _    => resultQuery.append(" OR ? = NULL ")
		}*/
    if (dcNr != null && !dcNr.trim().equals("")) {
      resultQuery.append(" and zb.lager_lief_nr   in (" + UFMUtils.doSplit(dcNr) + ") ")
    }

    /*
					 * cut of time is not  given
					 */

    /*( cut != null && !cut.equals(""))  match {
        //case true => resultQuery.append(" and ze.eksg = ? ")
        case false    => resultQuery.append(" OR ? = NULL ")   // Criteria will not contribute to the search, It is only here to ensure that the bind variable is used.

    }*/
  
    resultQuery
  } //end of getWhereClause		

  def getWhereClauseForExistingOrds(): StringBuffer = {
    var resultQuery = new StringBuffer()

    /*
					 * storeHierLfd given
					 */
    (storeHierLfd != null && !storeHierLfd.equals("")) match {
      case true => resultQuery.append(" and  a.hier_lfd   = ? ")
      case _    => resultQuery.append(" OR ? = NULL ")

    }

    /*
					 * ordDaye given
					 */

    (ordDay != null) match {
      case true => resultQuery.append(" AND  trunc(a.bestell_dat)  = trunc( ? ) ")
      case _    => resultQuery.append(" OR ? = NULL ")
    }

    resultQuery
  }

  /* to get the open stock based on the store hier lfd  */
  def getWhereClauseForOpenStock(): StringBuffer = {
    var resultQuery = new StringBuffer()

    /*
					 * storeHierLfd given
					 */

    (storeHierLfd != null && !storeHierLfd.equals("")) match {
      case true => resultQuery.append(" and  naba.hier_lfd   = ? ")
      case _    => resultQuery.append(" OR ? = NULL ")

    }

    resultQuery
  }

   /* ufm-584 mandatory assortment code  */
  def getWhereClauseForAssortCodes(): StringBuffer = {
    var resultQuery = new StringBuffer()
    if (mandArticles!=null && !mandArticles.equals(""))
    {
       if(mandArticles.equals(RootAppConstants.MANDATORY)){resultQuery.append("  and nvl(x.ur6_srt,'DUMMY') in (SELECT REGEXP_SUBSTR(x.mandatCode,'[^,]+',1,LEVEL) FROM DUAL")
         resultQuery.append("  CONNECT BY REGEXP_SUBSTR(x.mandatCode,'[^,]+',1,LEVEL) is not null)")
         } 
      else if(mandArticles.equals(RootAppConstants.N0N_MANDATORY)) { resultQuery.append("and nvl(x.ur6_srt,'DUMMY') not in (SELECT REGEXP_SUBSTR(x.mandatCode,'[^,]+',1,LEVEL) FROM DUAL")
      resultQuery.append(" CONNECT BY REGEXP_SUBSTR(x.mandatCode,'[^,]+',1,LEVEL) is not null)")
      
      }
   
    }
    resultQuery
  }
  
  /* ufm-747 mandatory assortment code  */
  def getWhereClauseForACLCodes(): StringBuffer = {
    var resultQuery = new StringBuffer()
    if (mandArticles!=null && !mandArticles.equals(""))
    {
       if(mandArticles.equals(RootAppConstants.MANDATORY)){resultQuery.append("  and nvl(x.art_klasse_dispo,'DUMMY') in (SELECT REGEXP_SUBSTR(x.mandatCode,'[^,]+',1,LEVEL) FROM DUAL")
         resultQuery.append("  CONNECT BY REGEXP_SUBSTR(x.mandatCode,'[^,]+',1,LEVEL) is not null)")
         } 
      else if(mandArticles.equals(RootAppConstants.N0N_MANDATORY)) { resultQuery.append("and nvl(x.art_klasse_dispo,'DUMMY') not in (SELECT REGEXP_SUBSTR(x.mandatCode,'[^,]+',1,LEVEL) FROM DUAL")
      resultQuery.append(" CONNECT BY REGEXP_SUBSTR(x.mandatCode,'[^,]+',1,LEVEL) is not null)")
      
      }
   
    }
    resultQuery
  }
  
   /* ufm-747 mandatory assortment code  */
  def getWhereClauseForAssortCodes4NoNR(dis:String): StringBuffer = {
    var resultQuery = new StringBuffer()
    if (mandArticles!=null && !mandArticles.equals(""))
    {
       if(mandArticles.equals(RootAppConstants.MANDATORY)){resultQuery.append("""  AND nvl(ur6_srt,'DUMMY') IN(SELECT REGEXP_SUBSTR('""" +dis+ """','[^,]+',1,LEVEL) FROM DUAL CONNECT BY REGEXP_SUBSTR('""" +dis+ """','[^,]+',1,LEVEL) IS NOT NULL)""")
         } 
      else if(mandArticles.equals(RootAppConstants.N0N_MANDATORY)) { resultQuery.append(""" AND nvl(ur6_srt,'DUMMY') not IN(SELECT REGEXP_SUBSTR('""" +dis+ """','[^,]+',1,LEVEL)FROM DUAL CONNECT BY REGEXP_SUBSTR('""" +dis+ """','[^,]+',1,LEVEL) IS NOT NULL)""")      
      }
   
    }
    resultQuery
  }
  
   /* ufm-747 mandatory assortment code  */
  def getWhereClauseForArtClassCode4NoNR(dis:String): StringBuffer = {
    var resultQuery = new StringBuffer()
    if (mandArticles!=null && !mandArticles.equals(""))
    {
       if(mandArticles.equals(RootAppConstants.MANDATORY)){resultQuery.append("""  AND nvl(art_klasse_dispo,'DUMMY') IN(SELECT REGEXP_SUBSTR('""" +dis+ """','[^,]+',1,LEVEL) FROM DUAL CONNECT BY REGEXP_SUBSTR('""" +dis+ """','[^,]+',1,LEVEL) IS NOT NULL)""")
         } 
      else if(mandArticles.equals(RootAppConstants.N0N_MANDATORY)) { resultQuery.append(""" AND nvl(art_klasse_dispo,'DUMMY') not IN(SELECT REGEXP_SUBSTR('""" +dis+ """','[^,]+',1,LEVEL)FROM DUAL CONNECT BY REGEXP_SUBSTR('""" +dis+ """','[^,]+',1,LEVEL) IS NOT NULL)""")      
      }
   
    }
    resultQuery
  }
  
  /* To set the logged in user id */
  def loggedInUserID = loggedInUsrID
  def loggedInUserID_=(s: String): Unit = {
    loggedInUsrID = s
  }

  def projetVlXdId = projVlXdId
  def projetVlXdId_=(i: Int): Unit = {
    projVlXdId = i
  }

  /** To get/set the required comments  */
  def cutOffTime1 = _cutOffTime1
  def cutOffTime1_=(value: String): Unit = {
    _cutOffTime1 = value
  }

  /** To get/set the required comments  */
  def cutOffTime2 = _cutOffTime2
  def cutOffTime2_=(value: String): Unit = {
    _cutOffTime2 = value
  }

  /** To get/set the required releaseStatus1  */
  def releaseStatus1 = _releaseStatus1
  def releaseStatus1_=(value: Boolean): Unit = {
    _releaseStatus1 = value
  }

  /** To get/set the required releaseStatus2  */
  def releaseStatus2 = _releaseStatus2
  def releaseStatus2_=(value: Boolean): Unit = {
    _releaseStatus2 = value
  }

  /** To get/set the required releaseTime1  */
  def releaseTime1 = _releaseTime1
  def releaseTime1_=(value: String): Unit = {
    _releaseTime1 = value
  }

  /** To get/set the required releaseTime2  */
  def releaseTime2 = _releaseTime2
  def releaseTime2_=(value: String): Unit = {
    _releaseTime2 = value
  }

  /** To get/set the required dcList  */
  def dcList = _dcList
  def dcList_=(value: java.util.Collection[String]): Unit = {
    val tmp = ArrayBuffer[String]()
    tmp.appendAll(value)
    _dcList = tmp
  }

  //
  //  	  	/** To get/set the required useMultiConn  */
  //  	def useMultiConn = _useMultiConn
  //	def useMultiConn_=(value: Boolean): Unit = {		
  //		_useMultiConn = value
  //	} 	  	
  //  	
  //  	  	/** To get/set the required noOfRecordPerConn  */
  //  	def noOfRecordPerConn = _noOfRecordPerConn
  //	def noOfRecordPerConn_=(value: Int): Unit = {		
  //		_noOfRecordPerConn = value
  //	}   	
  
  
	def getOpenOrderNotNRWhereString(): (StringBuffer,StringBuffer,StringBuffer,StringBuffer)  = {

	    var resultQuery1 = new StringBuffer()
	    var resultQuery2 = new StringBuffer()
	    var resultQuery3 = new StringBuffer()
	    var resultQuery4 = new StringBuffer()
	    
	    if(artNr != null && !artNr.trim().equals("")) {
	    resultQuery1.append(" and b.art_nr in (" + UFMUtils.doSplit(artNr) + ") ")
	    resultQuery2.append(" and sa.art_nr in (" + UFMUtils.doSplit(artNr) + ")  ")
	    resultQuery3.append(" and oa.art_nr in (" + UFMUtils.doSplit(artNr) + ")  ")
	    resultQuery4.append(" and oart.art_nr in (" + UFMUtils.doSplit(artNr) + ") )")
	    }else resultQuery4.append(")")
	    (resultQuery1,resultQuery2,resultQuery3,resultQuery4)
	    
	}   
	def getproc7queryString(): (StringBuffer,StringBuffer)  = {

	    var resultQuery1 = new StringBuffer()
	    var resultQuery2 = new StringBuffer()
	       
	    resultQuery1.append("and (a.liefer_dat >= trunc(sysdate)) and b.art_nr=?   and b.var=?    and b.gebi_nr=?")
	    resultQuery2.append("and (o.liefer_dat >= trunc(sysdate)) and oa.art_nr=?   and oa.var=?   and oa.gebi_nr=?")
	    
	    /*if(dcNr != null && !dcNr.trim().equals("")) {
			resultQuery1.append(" and a.LAGER_LIEF_NR   in (" + UFMUtils.doSplit(dcNr) + ") " )
			} */ 
	    
	    (resultQuery1,resultQuery2)
	    
	}
	
/*	def getBc2OpenOrdersqueryString(): (StringBuffer,StringBuffer)  = {

	    var resultQuery1 = new StringBuffer()
	    var resultQuery2 = new StringBuffer()
	       
	    resultQuery1.append("and c.sperr_stat=2 and (a.liefer_dat >= trunc(sysdate))")
	    resultQuery2.append("and (o.liefer_dat >= trunc(sysdate))and c.sperr_stat=2")
	    if(artNr != null && !artNr.trim().equals("")) {
	    resultQuery1.append(" and b.art_nr in (" + UFMUtils.doSplit(artNr) + ") ")
	    resultQuery2.append(" and oa.art_nr in (" + UFMUtils.doSplit(artNr) + ")  ")
	    } 
	    
	    (resultQuery1,resultQuery2)
	    
	}*/
	
	def getBc2StocqueryString(): (StringBuffer,StringBuffer)  = {

	    var resultQuery1 = new StringBuffer()
	    var resultQuery2 = new StringBuffer()
	       
	    resultQuery1.append("and c.sperr_stat=2 and (c.menge_stk>0)")
	    resultQuery2.append("and (c.menge_stk>0) and c.sperr_stat=2")
	    if(artNr != null && !artNr.trim().equals("")) {
	    resultQuery1.append(" and b.art_nr in (" + UFMUtils.doSplit(artNr) + ") ")
	    resultQuery2.append(" and oa.art_nr in (" + UFMUtils.doSplit(artNr) + ")  ")
	    } 
	    
	    (resultQuery1,resultQuery2)
	    
	}
def getWhereClauseStoreSalesInfoQry(): StringBuffer ={
   val resultQuery = new StringBuffer()
   if(artNr != null && !(artNr.trim().equals(""))) resultQuery.append(" and sales.art_nr in (" + UFMUtils.doSplit(artNr) + ") ")
   resultQuery.append("order by sales.art_nr,sales.var,sales.gebi_nr,trans_dat desc")
   resultQuery
}
}//end of entity class.



