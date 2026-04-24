package net.metrosystems.ufm.storeordertransfer.entity

import java.sql.ResultSet
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger._
import java.util.{ Date, TimeZone }
import scala.collection.mutable.ListBuffer
import java.sql.SQLException
import net.metrosystems.base.web.RootApp
import net.metrosystems.base.util.DateUtil
import java.sql.PreparedStatement
import java.sql.Connection
import java.text.SimpleDateFormat;
import scala.collection.mutable.HashMap

@serializable
class StOrdTransGlue(val filterEnty: StrOrdTransFilterEntity) extends DBGlue[StOrdTransEntity] {

  log.debug("call StOrdTransGlue")

  def defaultMapping = (rs: ResultSet) => new StOrdTransEntity(rs.getInt("timeFlag"),
    rs.getString("cutOffTime1"),
    rs.getString("cutOffTime2"),
    rs.getInt("sid"),
    rs.getInt("strhierlfd"),
    rs.getInt("boxInfo"),
    rs.getString("storeName"),false,false)

  def load(id: Int) = _load("", List(id)).head
  def save(entitiy: StOrdTransEntity) = {}
  def update(entity: StOrdTransEntity) = {}
  def loadAll = _load("", Nil)

  // time zone is used to show cutoff times according to country time zones
  val timeZone = RootApp.timeZone
  val timeFormat = DateUtil.timeFormat
  var sdf  = new SimpleDateFormat("Z")
  var dbTimeZone=""

  /** This method gets store transfer information only the stores  which have cutoff times */
  def loadFilter: List[StOrdTransEntity] = {
    try {
      val sotFilterQuery = sotFilterQueryHead + filterEnty.getWhereClause()
      log.debug("Store Order Transfer Search Query" + sotFilterQuery)
      _load(sotFilterQuery, Nil)
    } catch {
      case sqlE: SQLException => {
        log.error("Load all store order transfer failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("Load all store order transfer failed")
        throw e
      }
    }
  } //end of loadFilter
  
  
  /** This method gets store transfer information only the stores  which have cutoff times */
  def loadSavedFilter: List[StOrdTransEntity] = {
    try {
      val sotFilterQuery = getStoreInSavedStatus()
      log.debug("Store Order Transfer Search Query" + sotFilterQuery)
      _load(sotFilterQuery, Nil)
    } catch {
      case sqlE: SQLException => {
        log.error("Load all store order transfer failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("Load all store order transfer failed")
        throw e
      }
    }
  } //end of loadFilter

  /** This method is used to get all stores information either store have cutoffTime or not  */
  def getAllStoresInfo(puar:String): ListBuffer[StOrdTransEntity] = {
    log.debug("Store Order Transfer getAllStoresInfo call")
    var storeInfo = List[StOrdTransEntity]()
    var storeInfo4SavedArt = List[StOrdTransEntity]()
    var validStores = ListBuffer[StOrdTransEntity]()
    var assortForPuarStrForCutOff1= ListBuffer[Int]()
    var assortForPuarStrForCutOff2= ListBuffer[Int]()
    var assortmentsOfFinStatusInImport=ListBuffer[Int]()
    var storeImpCot1GreaterThnCurrTime = false
    var storeImpCot2GreaterThnCurrTime = false
    var zone    =""
    
    try {
      storeInfo = loadFilter
      storeInfo4SavedArt=loadSavedFilter
      validStores = getValidStores
     
        val puarMaxCutoffs1Map= getMaxCutoffsForPuarStr(puar,1)
        val puarMaxCutoffs2Map= getMaxCutoffsForPuarStr(puar,2)
        val storeCOTCountMap  = getStorePosMap()
        
        val storeMaxCutoffsMap= getCutoffsForStore(puar)
	//set local time zone if both  db time zone and country time zone is different        
        sdf.setTimeZone(TimeZone.getTimeZone(timeZone))
		     zone = sdf.format(new Date())
		     if(!zone.equals(dbTimeZone)){  
		         timeFormat.setTimeZone(TimeZone.getTimeZone(timeZone))  
		       }
			   
      validStores.foreach(ele => {
      var puarMaxCutoffs1=  List[(Int, Int, String, String)]()
      var puarMaxCutoffs2=  List[(Int, Int, String, String)]()
      var storeMaxCutoffs =List[(Int, String, String)]()
      var count= 0
        assortForPuarStrForCutOff1 = getAssortments(puar,ele.strLieflfd,1)
        if(puarMaxCutoffs1Map.contains((puar.toInt,ele.strLieflfd)))  puarMaxCutoffs1 = puarMaxCutoffs1Map.get((puar.toInt,ele.strLieflfd)).get
        if(puarMaxCutoffs2Map.contains((puar.toInt,ele.strLieflfd)))  puarMaxCutoffs2 = puarMaxCutoffs2Map.get((puar.toInt,ele.strLieflfd)).get
        
        if(storeMaxCutoffsMap.contains(ele.strLieflfd)) storeMaxCutoffs= storeMaxCutoffsMap.get(ele.strLieflfd).get
       
         assortmentsOfFinStatusInImport++=getAssortmentsOfFinStatusInImport(puar,ele.strLieflfd.toString(),1)
          if(assortmentsOfFinStatusInImport.contains(0)) ele.storeImpCot1Check=true
         else
          {
           if(storeMaxCutoffs.nonEmpty && storeMaxCutoffs.head._2!=null ) {
            if(StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)).substring(0, 5)) > StringHHmmToIntHHmm(storeMaxCutoffs.head._2)) storeImpCot1GreaterThnCurrTime=true
            }
          else
          {
            if(puarMaxCutoffs1.nonEmpty && puarMaxCutoffs1.head._3!=null) {
            if(StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)).substring(0, 5)) > StringHHmmToIntHHmm(puarMaxCutoffs1.head._3)) storeImpCot1GreaterThnCurrTime = true
          }
          }
          assortmentsOfFinStatusInImport.foreach(ele=>{
           if(assortForPuarStrForCutOff1.contains(ele)) count=count+1
           }) 
           if(count==assortForPuarStrForCutOff1.size ||  storeImpCot1GreaterThnCurrTime) ele.storeImpCot1Check=true
          }
        /* Clearing list and setting count for the cutoff2 actions*/
           assortmentsOfFinStatusInImport.clear; count=0
      
           assortmentsOfFinStatusInImport++=getAssortmentsOfFinStatusInImport(puar,ele.strLieflfd.toString(),2)
           assortForPuarStrForCutOff2 = getAssortments(puar,ele.strLieflfd,2)
            if(assortmentsOfFinStatusInImport.contains(0)) ele.storeImpCot2Check=true
         else
          {
           
           if(storeMaxCutoffs.nonEmpty && storeMaxCutoffs.head._3!=null) {
            if(StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)).substring(0, 5)) > StringHHmmToIntHHmm(storeMaxCutoffs.head._3 )) storeImpCot2GreaterThnCurrTime = true
        }
          else
          {
            if(puarMaxCutoffs2.nonEmpty && puarMaxCutoffs2.head._4!=null) {
             if(StringHHmmToIntHHmm(DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0)).substring(0, 5)) > StringHHmmToIntHHmm(puarMaxCutoffs2.head._4)) storeImpCot2GreaterThnCurrTime = true
          }
          }
          assortmentsOfFinStatusInImport.foreach(ele=>{
           if(assortForPuarStrForCutOff2.contains(ele)) count=count+1
         }) 
           
         if(count==assortForPuarStrForCutOff2.size ||  storeImpCot2GreaterThnCurrTime) ele.storeImpCot2Check=true
          }
        storeImpCot1GreaterThnCurrTime=false;storeImpCot2GreaterThnCurrTime=false
       assortForPuarStrForCutOff1.clear(); assortForPuarStrForCutOff2.clear()
       assortmentsOfFinStatusInImport.clear()
        
        log.debug("Current country time" + DateUtil.getLocalDateTime(DateUtil.dateTimewithSecsFormat.format(new Date().getTime - 0))) 
        storeInfo.foreach(st => {
          if (ele.sid == st.sid) {
            ele.timeFlag_=(st.timeFlag)
            
            
            /**
             * based on time flag information we are setting box1, box2,cutoffTime1 and cutofftime2 Information
             * if timeFlag == 1 then setting box info to Box1, cutoffTime1 and vice-versa
             */
            ele.timeFlag match {
              case 1 =>
                ele.box1 += st.boxInfo
                ele.cutOffTime1_=(parseCutoffTime(st.cutOffTime1))
               // ele.savedCutOffTime1_=(storeCOTCountMap.get((ele.strLieflfd,1)).toString)
              case 2 =>
                ele.box2 += st.boxInfo
                ele.cutOffTime2_=(parseCutoffTime(st.cutOffTime1))
               // ele.savedCutOffTime2_=(storeCOTCountMap.get((ele.strLieflfd,2)).toString)
            }
           }
        })
        
        storeInfo4SavedArt.foreach(st => {
          if (ele.sid == st.sid) {
            ele.timeFlag_=(st.timeFlag)
            
            
            /**
             * based on time flag information we are setting box1, box2,cutoffTime1 and cutofftime2 Information
             * if timeFlag == 1 then setting box info to Box1, cutoffTime1 and vice-versa
             */
            ele.timeFlag match {  
              case 1 =>
                //ele.box1 += st.boxInfo
                //ele.cutOffTime1_=(parseCutoffTime(st.cutOffTime1))
                //val test=storeCOTCountMap.get((ele.strLieflfd,1)).get
                ele.savedCutOffTime1_=( if(storeCOTCountMap.isDefinedAt((ele.strLieflfd,1)))(storeCOTCountMap.get((ele.strLieflfd,1)).get).toString  else " ")
              case 2 =>
                //ele.box2 += st.boxInfo
                //ele.cutOffTime2_=(parseCutoffTime(st.cutOffTime1))
                ele.savedCutOffTime2_=( if(storeCOTCountMap.isDefinedAt((ele.strLieflfd,2)))(storeCOTCountMap.get((ele.strLieflfd,2)).get).toString  else " ")
            }
           }
        })
      })
    } catch {
      case sqlE: SQLException => {
        log.error("getAllStoresInfo()  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("getAllStoresInfo()  failed")
        throw e
      }
    }
    validStores
  } // end of getAllStoresInfo

  /** This method gets all valid stores based on SL */
  def getValidStores(): ListBuffer[StOrdTransEntity] = {
    var validStores = ListBuffer[StOrdTransEntity]()
    log.debug("Store Order Transfer getValidStores call")
    try {
      val storeMD = RootApp.proxyMD.getStoreInfoMap().values.toList
      validStores.++=(storeMD.map(ele => StOrdTransEntity(0, "", "", ele.stNr, ele.stHierLfd, 0, ele.stName,false,false)))
    } catch {
      case sqlE: SQLException => {
        log.error("getValidStores()  failed")
        throw sqlE
      }
      case e: Exception => {
        log.error("getValidStores()  failed")
        throw e
      }
    }
    validStores
  } // end of getValidStores
  
  
  /** This method is used to convert date and time based on time zone*/
  def parseCutoffTime(cutoffTime: String) = {
    var displayTime = ""
    try {
      displayTime = (cutoffTime != null) match {
        case true => timeFormat.format(DateUtil.dateTimewithSesFormat.parse(cutoffTime))
        case _ => cutoffTime
      }
    } catch {
      case e: Exception => log.error("parseCutoffTime method failed",e)
    }
    displayTime
  }
  
    
   def getAssortments(puar:String,StrId:Int,cutOff:Int): ListBuffer[Int] = {
    var con:Connection = null
    var assortmentWithSameTimeList=ListBuffer[Int]()
     try {
       con = RootApp.datasource.getConnection()
        val pstmt = con.prepareStatement(AssortmentForPuarStr)
        pstmt.setInt(1,StrId)
        pstmt.setInt(2,puar.toInt)
        pstmt.setInt(3,cutOff)
        val rs = pstmt.executeQuery()
        while(rs.next)
        {
          val projID=rs.getInt("projekt_xd_id")
          assortmentWithSameTimeList+=projID
        }
         if(rs!=null)
          rs.close()
        if(pstmt!=null)
          pstmt.close()
          
    }catch{
   
      case sqlE: SQLException => {
        log.error("  unable to getAssortments  due to sql exception", sqlE)

      }
      case e: Throwable => {
        log.error(" failed to load Assortments ", e)

      }
    }
    finally {
      if (con != null) con.close()
    } //end of try       
  
   assortmentWithSameTimeList=assortmentWithSameTimeList.distinct.sorted 
    assortmentWithSameTimeList
    
  } //end of getAssortments
   
   
    def getMaxCutoffsForPuarStr(puar:String,cutoff:Int): Map[(Int, Int), List[(Int, Int, String, String)]] = {
      var con:Connection = null
   
    
     var maxCutOffsForPuarList=List[(Int,Int,String,String)]()
     var maxCutOffsForPuarMap=Map[(Int, Int), List[(Int, Int, String, String)]]()
       try {
          con = RootApp.datasource.getConnection()
           val maxCutOffsForPuarForStr = getmaxCutOffsForPuarForStr()
        val pstmt = con.prepareStatement(maxCutOffsForPuarForStr)
        log.debug("Get getMaxCutoffsForPuarStr:\n" + maxCutOffsForPuarForStr)
        pstmt.setInt(1,puar.toInt)
         pstmt.setInt(2,cutoff)
        val rs = pstmt.executeQuery()
        while(rs.next)
        {
          
          val puar=rs.getInt("puar")
          val strLfd=rs.getInt("HIER_LFD")
          val cot1=rs.getString("COT1")
          val cot2=rs.getString("COT2")
          maxCutOffsForPuarList =(puar,strLfd, cot1,cot2) :: maxCutOffsForPuarList
       }
        maxCutOffsForPuarMap= maxCutOffsForPuarList.groupBy(ele=>(ele._1,ele._2))
      
         if(rs!=null)
          rs.close()
        if(pstmt!=null)
          pstmt.close()
    }catch{
   
      case sqlE: SQLException => {
        log.error("  unable to load getMaxCutoffsForPuar  due to sql exception", sqlE)

      }
      case e: Throwable => {
        log.error(" failed to getMaxCutoffsForPuar ", e)

      }

    
    }
    finally {
      if (con != null) con.close()
    } //end of try       
  maxCutOffsForPuarMap
   } //end of getMaxCutoffsForPuar
   
   def getCutoffsForStore(puar:String): Map[Int, List[(Int, String, String)]] = {
      var con:Connection = null
      var maxCutOffsForStoreList=List[(Int,String,String)]()
      var maxCutOffsForStoreMap=Map[Int, List[(Int, String, String)]]()
       try {
        con = RootApp.datasource.getConnection()
        val cutoffsForStore = getcutoffsForStore()
        val pstmt = con.prepareStatement(cutoffsForStore)
        log.debug("Get getCutoffsForStore:\n" + cutoffsForStore)
        pstmt.setInt(1,puar.toInt)
        val rs = pstmt.executeQuery()
        while(rs.next)
        {
          val strid=rs.getInt("strid")
          val cot1=rs.getString("COT1")
          val cot2=rs.getString("COT2")
          maxCutOffsForStoreList =(strid,cot1,cot2) :: maxCutOffsForStoreList
        }
           maxCutOffsForStoreMap= maxCutOffsForStoreList.groupBy(_._1)
       
         if(rs!=null)
          rs.close()
        if(pstmt!=null)
          pstmt.close()
		  
		  val stmt = con.createStatement()
          val qry = "select replace( substr(to_char(systimestamp),instr(to_char(systimestamp), '+',1,1),6),':','') as zone from dual"
              val rst = stmt.executeQuery(qry)
         
              while (rst.next)
              {
                  dbTimeZone=rst.getString("zone")
              }
           
           if(rst!=null)
          rst.close()
        if(stmt!=null)
          stmt.close()
    }catch{
   
      case sqlE: SQLException => {
        log.error("  unable to load the cutoff times  due to sql exception", sqlE)

      }
      case e: Throwable => {
        log.error(" failed to load the cutoff times ", e)

      }

    
    }
    finally {
      if (con != null) con.close()
    } //end of try       
  maxCutOffsForStoreMap
   } //end of getMaxCutoffsForPuar
   
  /* convert string into int without this(: of HH:mm) */
  def StringHHmmToIntHHmm(hhmm: String): Int = {
    val time = Integer.parseInt(hhmm.replace(":", "").substring(0, 4)) // convert string into int without this(: of HH:mm) 
    time
  }
 
  def getAssortmentsOfFinStatusInImport(puar:String,storeHierLfd:String,cutOff:Int):ListBuffer[Int]={
      var pstmt: PreparedStatement = null
      var rs: ResultSet = null
      var assortFinList= new ListBuffer[Int]
      var assortId:Int=0
      val con = RootApp.datasource.getConnection() 
   
      try{
        
      
      val pstmt = con.prepareStatement(AssortmentsOfFinStatusInImport)
      pstmt.setInt(1, puar.toInt)
      pstmt.setInt(2,storeHierLfd.toInt)
      pstmt.setInt(3,cutOff)
      
        val rs = pstmt.executeQuery()
        
        while(rs.next)
        {
          assortId = rs.getInt("project_id") 
           assortFinList+=assortId
           
        }
     }
      catch{
   
      case sqlE: SQLException => {
        log.error("  unable to getAssortmentsOfFinStatusInImport  due to sql exception", sqlE)

        }
      case e: Throwable => {
        log.error(" failed to getAssortmentsOfFinStatusInImport ", e)

      }

    
    }
    finally {
      
       if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if(con!=null) con.close()
    } //end of try 
      assortFinList
    }

  
  
  def getStorePosMap(): HashMap[(Int,Int),Int] = {
    var con:Connection=null
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var storePosTuple = new HashMap[(Int,Int),Int]()  
    try {    
      con=RootApp.datasource.getConnection    
      pstmt = con.prepareStatement(getPositionForStore)
      pstmt.setDate(1,DateUtil.toSqlDate(filterEnty.ordDay))
      pstmt.setInt(2,filterEnty.puar.toInt)
      rs = pstmt.executeQuery()
      while (rs.next()) {   
        var pos =rs.getInt("pos")
        var sid =rs.getInt("hier_lfd")
        var cotNum=rs.getInt("COT")          
        storePosTuple += ( (sid,cotNum)-> pos)
      }
    } catch {
      case sqlE: SQLException => {
        log.error("storePosTuple() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("storePosTuple() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
      if(con!=null)con.close()
    }
    storePosTuple
  }// getStorePosMap
  
  
  var sotFilterQueryHead = """
    
					    SELECT   zeitpunkt_markt_import AS cutofftime1,
    							NULL AS cutofftime2, 
    							bkz AS SID,
                  hier_lfd as strhierlfd,
    							SUM (boxes) AS boxinfo, 
    							erste_zweite_lief_kz AS timeflag,
    							NULL storename
    					FROM (SELECT DISTINCT stores.bkz, stores.hier_lfd, s.zeitpunkt_markt_import, sa.art_nr,sa.var,
                            (  sa.soll_menge_1
                             + sa.soll_menge_2
                             + sa.soll_menge_3
                             + sa.soll_menge_4
                            )
                          / (select case when sa.miab_menge=0 then 1 else sa.miab_menge end from dual) boxes,
                          s.erste_zweite_lief_kz
                     FROM zb_bestellung s,
                          zb_bkz_verteilung sa,
                          (SELECT *
                             FROM zb_rt_bkz2_view
                            WHERE TRUNC (SYSDATE) BETWEEN gueltig_ab AND gueltig_bis
                              AND NVL (kz_schliessung, 0) = 0
                              AND NVL (kz_bkz_art, 0) = 0
                              AND bkz !=
                                   c02k01.c02p02_get_par_n ('ZB',
                                                            'SIEBEL_STORE',
                                                            555
                                                           )) stores,
                          zb_projektartikel_xd pa,
                          zb_projekte_xd p,
                          zb_eksg_xd eksg
                    WHERE s.tid = sa.tid
                      AND s.hier_lfd = stores.hier_lfd
                      AND pa.projektartikel_xd_id = sa.projektartikel_xd_id
                      AND p.projekt_xd_id = pa.projekt_xd_id
                      AND p.eksg_xd_id = eksg.eksg_xd_id
                      AND sa.soll_menge_1 > 0
                      AND (s.zeitpunkt_markt_import IS NOT NULL)
    
    				"""
  val AssortmentsOfFinStatusInImport="""select projekt_xd_id project_id, hier_lfd, eksg puar,best_ende_zeit cutoff from zb_t_markt_best_temp_xd where
bestell_dat=trunc(sysdate) and status='FIN'  and eksg=? and hier_lfd=? and best_ende_zeit=?"""
  
  
    private val AssortmentForPuarStr="""  
   SELECT  distinct projekt_xd_id FROM zb_bestellung  WHERE  BESTELL_DAT = TRUNC(SYSDATE) 
 AND HIER_LFD    =? AND EKSG_XD_ID IN (SELECT DISTINCT EKSG_XD_ID FROM ZB_EKSG_XD WHERE EKSG=?) 
 and bestell_typ in('BBST','STAS','DSD')
 and projekt_xd_id IS NOT NULL
AND erste_zweite_lief_kz=?"""
    
  def getmaxCutOffsForPuarForStr(): String = {   
    val maxCutOffsForPuarForStr ="""select distinct 
ek.eksg as puar,
B.HIER_LFD as HIER_LFD,
 max(NVL(PRO.COT1,EKSG.BEST_ENDE_ZEIT1)) AS COT1, 
 max(NVL(PRO.COT2,EKSG.BEST_ENDE_ZEIT2)) AS COT2

From  
   zb_eksg_best_ende_xd eksg 
   ,zb_projekte_xd  pro 
   ,zb_t_liefertage lief 
   ,ZB_EKSG_XD  EK 
  ,ZB_BESTELLUNG B 
  where lief.projekt_xd_id=pro.projekt_xd_id 
  AND PRO.PROJEKT_XD_ID  = B.PROJEKT_XD_ID 
  and eksg.eksg_xd_id=pro.eksg_xd_id 
  AND EK.EKSG_XD_ID=PRO.EKSG_XD_ID
  and PRO.PROJEKT_XD_ID IS NOT NULL
  and eksg.HIER_LFD_MARKT is null 
  and B.bestell_typ in('BBST','STAS','DSD')
  and TRUNC(SYSDATE) = TRUNC(lief.order_date)
  AND TRUNC(SYSDATE) = TRUNC(BESTELL_DAT) 
  and ek.eksg=?
  and b.erste_zweite_lief_kz=?
  GROUP BY ek.eksg,B.HIER_LFD"""
  maxCutOffsForPuarForStr
  }
  
  
 def getcutoffsForStore(): String = {   
   val cutoffsForStore ="""select distinct eksg.HIER_LFD_MARKT as strid,
EKSG.BEST_ENDE_ZEIT1 AS COT1, 
EKSG.BEST_ENDE_ZEIT2 AS COT2
From  
   zb_eksg_best_ende_xd eksg 
   ,ZB_EKSG_XD  EK 
where ek.eksg_xd_id=eksg.eksg_xd_id
  and eksg.HIER_LFD_MARKT IS NOT NULL
  and ek.eksg=?""" 
  cutoffsForStore
}

 def getPositionForStore(): String = {   
   val cutoffsForStore =""" SELECT a.hier_lfd,BEST_ENDE_ZEIT as COT,count(b.subsys_art_nr) pos
FROM ZB_T_MARKT_BEST_TEMP_XD a,
  ZB_T_MARKT_BEST_TEMP_ART_XD b
WHERE TRUNC(a.bestell_dat)  = TRUNC(?)
AND a.markt_best_temp_xd_id = b.markt_best_temp_xd_id
and a.status<> 'FIN'
and a.eksg=?
group by a.hier_lfd,BEST_ENDE_ZEIT""" 
  cutoffsForStore
}
 
 def getStoreInSavedStatus()="""
                      SELECT 
                  NULL AS cutofftime1,
    							NULL AS cutofftime2, 
    							stores.bkz AS SID,
                  a.hier_lfd as strhierlfd,
         					NULL AS boxinfo, 
    							a.BEST_ENDE_ZEIT AS timeflag,
         					stores.bname storename
FROM ZB_T_MARKT_BEST_TEMP_XD a,
  rt_bkz2 stores  
WHERE TRUNC(a.bestell_dat)="""+"\'"+DateUtil.getQueryDate(filterEnty.ordDay)+"\'"+""" 
and a.status<> 'FIN'
and stores.hier_lfd=a.hier_lfd
and a.eksg="""+ filterEnty.puar
 
}