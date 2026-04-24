package net.metrosystems.ufm.orderschema.osdefinition.entity

import java.sql.ResultSet
import java.util.Date
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger._
import net.metrosystems.base.util.DateUtil
import net.metrosystems.ufm.common.util.UFMUtils
import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.common.masterdata.ArticleInfoEntity
import net.metrosystems.base.web.RootApp
import java.sql.PreparedStatement
import java.sql.SQLException

class OSArticleSearchGlue extends DBGlue[OsDetailsArticleEntity] {
  
  //var for validation
  var valartnr=""
  var valdesc=""
  var valvarno = ""
  
  log.debug("call OSArticleSearchGlue")
  
  def defaultMapping = (rs: ResultSet) => new OsDetailsArticleEntity(rs.getInt("art_nr")
	  													    ,rs.getString("art_bez")
	  														,rs.getString("sorten_text")
	  														,rs.getInt("var")
	  														,rs.getInt("gebi_nr")
	  														,rs.getDate("max_gueltig_ab"), 
	  														rs.getDate("max_gueltig_bis"))
  
  def load(id: Int) = _load("", List(id)).head  
  def save() = {}
  def save(entitiy: OsDetailsArticleEntity) = {}
  def update(entity: OsDetailsArticleEntity) = {}

  def loadAll() = {
	  try {
		  _load("""select art_nr, art_bez, sorten_text, var, gebi_nr, max_gueltig_ab, max_gueltig_bis 
					from zb_artikel_view
					where sysdate between maj_gueltig_ab and maj_gueltig_bis
					and sysdate between max_gueltig_ab and max_gueltig_bis
					and sysdate between mam_gueltig_ab and mam_gueltig_bis""", Nil)
	  }
	  catch {
		case sqlE: Exception => {
			log.error("Load all Articles failed (SQL):" ,sqlE)
			throw sqlE
		}
		case e: Exception => {
			log.error("Load all Articles failed:" ,e)
			throw e
		}	
	  }
  }//end of loadAll
 
    
  def isOSFutureValid(refDate: Date) = refDate.compareTo(DateUtil.today) > 0
  /*
   * This method is used for article search of OS. Checking the activation in zb_ma_nww_aufl_dat
   * and to list the articles which are not part of other OS is done in single query. Index hints
   * are used to improve performance, still we have performance issues with the sql statement.
   * As part of QC 17515, the query is changed removed the check in zb_laeger table, we should show 
   * articles even if it is activated for commercial supplier
   * QC 17737 the condition corrected to avoid creation OS article if we have small OS periods in between
   * the newly created one
   */
  def loadFilter(artnr: String, desc: String, varnr:String, puar: Int, osValidFrom: Date, osValidTo: Date) = {
    val validFrom = if(isOSFutureValid(osValidFrom)) osValidFrom else DateUtil.getNextDayDate()
    val validTo = if(osValidTo==null) DateUtil.infiniteUtilDate else osValidTo
    valartnr=""; valdesc=""; valvarno = "";
    var artFilterQuery = """
			SELECT DISTINCT av.art_nr,
			  av.art_bez,
			  av.sorten_text,
			  av.var,
			  av.gebi_nr,
			  max_gueltig_ab,
			  max_gueltig_bis --- get related Article Data Information.
    		  , av.groessen_text sizetext 
			FROM zb_artikel_view av 
			WHERE 1=1
			AND EXISTS
			  (SELECT
			    /*+ index(a N16_PK)  */
			    1
			  FROM zb_ma_nww_aufl_dat a 
    		  --, ZB_LAEGER zl
			  WHERE 1       =1
			  --AND a.LIEF_NR = zl.LIEF_NR
			  AND TRUNC(?) BETWEEN a.gueltig_ab AND a.gueltig_bis
			  AND a.aktiv_status = 0
			  AND a.sperr_stat  <=2
			  AND a.gueltig_kz   =1
			  AND av.art_nr      =a.art_nr
			  AND av.var         =a.var
			  AND av.gebi_nr     = a.ek_gebi_nr
			  )
			AND NOT EXISTS
			  (SELECT
			    /*+ index(a HAQ_01)  */
			    1
			  FROM zb_best_schema_artikel_xd a
			  WHERE 1=1
              AND ( TRUNC(?) < gueltig_ab and trunc(?) > gueltig_bis
    		  OR ((TRUNC(?) BETWEEN gueltig_ab AND gueltig_bis) or (trunc(?) between gueltig_ab AND gueltig_bis))) 
			  AND av.art_nr  =a.art_nr
			  AND av.var     =a.var
			  AND av.gebi_nr = a.gebi_nr
			  ) 
			AND TRUNC(?) BETWEEN maj_gueltig_ab AND maj_gueltig_bis
			AND TRUNC(?) BETWEEN max_gueltig_ab AND max_gueltig_bis
			AND TRUNC(?) BETWEEN mam_gueltig_ab AND mam_gueltig_bis
			AND av.eksg = ?  	  
    	"""      
    var debugParamList:List[Any] = List()
    var result: ListBuffer[OsDetailsArticleEntity] = new ListBuffer()
    try {      
//      val artFilterQuery = """
//			select av.art_nr, av.art_bez, av.sorten_text, av.var, av.gebi_nr, max_gueltig_ab, max_gueltig_bis                                                                                                           --- get related Article Data Information.
//			  from zb_artikel_view av
//			 where (art_nr, var, gebi_nr) in (select distinct a.art_nr, a.var, a.ek_gebi_nr 
//			                                    from zb_ma_nww_aufl_dat a                                      --- join all articles, checked with conditions 
//			                                       , ma_ww_dat b, ZB_LAEGER zl                                                     --- with eksg 
//			                                   where a.art_nr = b.art_nr
//			                                     and a.LIEF_NR = zl.LIEF_NR
//			                                     and b.urb_eksg = ?
//			                                     and trunc(?) between a.gueltig_ab and a.gueltig_bis
//			                                     and trunc(?) between b.gueltig_ab and b.gueltig_bis
//			                                     and a.aktiv_status = 1
//			                                     and a.sperr_stat <=2
//			                                     and a.gueltig_kz=1
//			                                     and exists (
//			                                    SELECT rt2.hier_lfd  FROM zb_rt_bkz2_view rt2, zb_vl zv, rt_vl2 rv 
//			                                  """ + StoreInfoGlue.storeWhereClause + """     
//			                                  )
//			                                   minus
//			                                  select art_nr, var, gebi_nr                                               -- minus existing Order Schema Articles
//			                                    from zb_best_schema_artikel_xd  
//			                                   where trunc(?) between gueltig_ab and gueltig_bis)
//			  and trunc(?) between maj_gueltig_ab and maj_gueltig_bis
//			  and trunc(?) between max_gueltig_ab and max_gueltig_bis
//			  and trunc(?) between mam_gueltig_ab and mam_gueltig_bis
//			  and eksg = ?    	  
//    	"""
      debugParamList = List(validFrom, validFrom, validTo, validFrom, validTo, validFrom, validFrom, validFrom, puar)//
      appendFilter(artnr, desc, varnr)
      
      artFilterQuery = (artFilterQuery + valartnr + valdesc + valvarno) 
      
      /* To give the error info */
//      debugQry       = resultQry
//      debugParamList = paramList
      	log.info(" @@ Art Search Query" + artFilterQuery)
      
      result.appendAll(_load(artFilterQuery, debugParamList))
      setArticleInfo(result, validFrom)
    } catch {
      case sqlE: Exception => {
        log.error("Param List:" + debugParamList)
        log.error("Query:"      + artFilterQuery)
        log.error("Load all Articles failed (SQL):" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("Param List:" + debugParamList)
        log.error("Query:"      + artFilterQuery)
        log.error("Load all Articles failed:" ,e)
        throw e
      }
    }
    result
  }//end of loadFilter
  
  def setArticleInfo(artLi: ListBuffer[OsDetailsArticleEntity], date: Date): Unit = {
    var prst: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var artMD = ListBuffer[ArticleInfoEntity]()
    /* Get the In Memory Article Information */
    try {
      artMD = getMDArticleList()
    } catch {
      case e: Exception => {
        log.error("In memory data problem when seting the article information")
        throw e
      }
    }
    val con = RootApp.datasource.getConnection()
    try {
      artLi.foreach(artEle => {
        val ele = artMD.filter(_.avg == artEle.avg)
        if (!ele.isEmpty) {
          artEle.sgNr_=(ele.head.sgNr.toString)
          artEle.cbb_=(ele.head.cntBundle)
          artEle.art_bez_=(ele.head.articleDescription)
          artEle.sorten_text_=(ele.head.sortText)
          artEle.sizeText_=(ele.head.sizeText)
          artEle.subSys_=(ele.head.subSysNr)
        } else {
          try {
            prst = con.prepareStatement(artInfoQry.toString())
            prst.setDate(1, DateUtil.toSqlDate(date))
            prst.setInt(2, artEle.art_no)
            prst.setInt(3, artEle.varnr)
            prst.setInt(4, artEle.gebi_nr)
            prst.setDate(5, DateUtil.toSqlDate(date))
            prst.setDate(6, DateUtil.toSqlDate(date))
            prst.setDate(7, DateUtil.toSqlDate(date))
            rs = prst.executeQuery()
            while (rs.next()) {
              artEle.art_bez_=(rs.getString("artDesc"))
              artEle.sgNr_=(rs.getString("sgNr"))
              artEle.cbb_=(rs.getInt("content_bundle"))
              artEle.sorten_text_=(rs.getString("sorttext"))
              artEle.sizeText_=(rs.getString("sizetext"))
              artEle.subSys_=(rs.getInt("subsys"))
            } // end of while loop
          } finally {
            if (prst != null) prst.close()
            if (rs != null) rs.close()
          }
        }
      })
    } catch {
      case sqlE: SQLException => {
        log.error("setArticleInfo  failed:" ,sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setArticleInfo  failed:" ,e)
        throw e
      }
    } finally {
      if(con != null) con.close()
    }
  } // end  setArticleInfo
  
  /**get article list from In memory */
  def getMDArticleList(validityDate: Date = new Date()) = {
    /** Get the In Memory Article Information */
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    try {
      mdArtList = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(validityDate).values.toList)
    } catch {
      case e: Exception => {
        log.debug("In Memory Article  Failed:" , e)
        throw new Exception("In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArtList.size)
    mdArtList
  } //end of getMDArticleList


  //validation
  def check(chkartno: String, chkdesc: String, chkvarno: String) {

    if (chkartno == null) {
      valartnr = " and to_Char(av.art_nr) LIKE '%'"
    } else if (chkartno.contains("%")) {
      valartnr = " and to_Char(av.art_nr) LIKE '" + chkartno + "'"
    } else if (chkartno.contains("=") || chkartno.contains("<") || chkartno.contains(">")) {
      var chk = 0
      if (chk < chkartno.lastIndexOf("=")) {
        chk = chkartno.lastIndexOf("=")
      }
      if (chk < chkartno.lastIndexOf("<")) {
        chk = chkartno.lastIndexOf("<")
      }
      if (chk < chkartno.lastIndexOf(">")) {
        chk = chkartno.lastIndexOf(">")
      }
      var first = chkartno.substring(0, chk + 1)
      var sec = chkartno.substring(chk + 1)
      valartnr = " and av.art_nr " + first + " to_Number(" + sec + ")"
    } else {
      valartnr = " and to_Char(av.art_nr) IN (" + chkartno.replace(";", ",").replace(" ", ",") + ")"
    }

    //desc
    if (chkdesc == null) {
      valdesc = " and to_Char(av.art_bez) LIKE '%'"
    } else {
      valdesc = " and to_Char(av.art_bez) LIKE '" + chkdesc + "'"
    }

    //varno
    if (chkvarno == null) {
      valvarno = " and to_Char(av.var) LIKE '%'"
    } else if (chkvarno.contains("%")) {
      valartnr = " and to_Char(av.var) LIKE '" + chkvarno + "'"
    } else if (chkvarno.contains("=") || chkvarno.contains("<") || chkvarno.contains(">")) {
      var chk = 0
      if (chk < chkvarno.lastIndexOf("=")) {
        chk = chkvarno.lastIndexOf("=")
      }
      if (chk < chkvarno.lastIndexOf("<")) {
        chk = chkvarno.lastIndexOf("<")
      }
      if (chk < chkvarno.lastIndexOf(">")) {
        chk = chkvarno.lastIndexOf(">")
      }
      var first = chkvarno.substring(0, chk + 1)
      var sec = chkvarno.substring(chk + 1)
      valvarno = " and av.var " + first + " to_Number(" + sec + ")"
    } else {
      valvarno = " and to_Char(av.var) IN (" + chkvarno.replace(";", ",") + ")"
    }
  }
  
  def appendFilter(chkartno: String, chkdesc: String, chkvarno: String) {
    if (chkartno == null) {
      valartnr = " "
    } else if (chkartno.contains("=") || chkartno.contains("<") || chkartno.contains(">")) {
      valartnr = " and av.art_nr " + chkartno.trim() 
    } else {
      valartnr = " and av.art_nr IN (" + UFMUtils.doSplit(chkartno) + ")"
    }

    //desc
    if (chkdesc == null) {
      valdesc = " "
    } else {
      valdesc = " and av.art_bez LIKE '" + chkdesc + "'"
    }

    //varno
    if (chkvarno == null) {
      valvarno = " "
    } else if (chkvarno.contains("=") || chkvarno.contains("<") || chkvarno.contains(">")) {
      valvarno = " and av.var " + valvarno.trim() 
    } else {
      valvarno = " and av.var IN (" + UFMUtils.doSplit(chkvarno) + ")"
    }
  }   
  
  val artInfoQry = """
                        select 
						art.art_bez as artDesc 
    					,art.sg_nummer  sgNr
    					,art.gebi content_bundle 
						,art.sorten_text sorttext
			            ,art.groessen_text sizetext 
		  				,ZB150K01.getSubsysNr(art.art_nr, art.var, art.gebi_nr, ?, vl.hier_lfd)  subsys 
						from zb_artikel_view  art, zb_vl vl 
						where  1=1
						and rownum  = 1 
		  				and vl.kz_aktiv = 1  and vl.sub_in_hier_lfd is null  
						and art.art_nr  = ?
						and art.var     = ?
						and art.gebi_nr = ?
    					and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
          				and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
          				and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
	  				"""

  
}