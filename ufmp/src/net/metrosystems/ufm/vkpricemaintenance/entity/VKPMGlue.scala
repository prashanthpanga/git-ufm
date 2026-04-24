package net.metrosystems.ufm.vkpricemaintenance.entity

import java.sql.{ Connection, PreparedStatement, ResultSet, SQLException }
import scala.annotation.{ migration, serializable }
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.{ ArtDCStoreTreeEntity, ArticleInfoEntity }
import net.metrosystems.base.web.{ RootAppConstants, RootApp }
import net.metrosystems.base.util.StateChangeType
import scala.collection.mutable.HashMap
import net.metrosystems.ufm.common.util.UFMUtils
import net.metrosystems.base.util.DateUtil
import java.sql.CallableStatement
import java.sql.CallableStatement
import java.util.Date
import net.metrosystems.ufm.common.calc.ArtVarGeb
import net.metrosystems.ufm.common.masterdata.StoreInfoEntity

@serializable
class VKPMGlue(filterEnty: VKPMFilterEntity) extends DBGlue[VKPMFlatEntity] {

  def defaultMapping = (rs: ResultSet) => {
    VKPMFlatEntity(rs.getInt("art_nr"), rs.getInt("var"), rs.getInt("gebi_nr"), rs.getInt("lager_lief_nr"), rs.getFloat("avbp"), rs.getFloat("weightratio"), rs.getFloat("av_nnek"), rs.getInt("vk_gebi_nr"))

  } // end of  defaultMapping() 
  def loadAll() = _load("", Nil)
  def load(id: Int) = _load("", List(id)).head

  def save() = {}
  def save(entitiy: VKPMFlatEntity) = {}
  def update(entity: VKPMFlatEntity) = {}
  

  lazy val eksgId = getEksgId

  lazy val artDcStInfoMap = RootApp.proxyMD.getArtDCStoreInfoMap(filterEnty.ordDay)
  lazy val storeHierLfdMap = RootApp.proxyMD.getStoreInfoMap().map(ele => (ele._2.stHierLfd, ele._2.stNr,ele._2.stName))

  val filterCriteria = (ele: ArtDCStoreTreeEntity) => {
    (ele.projStatus.equalsIgnoreCase("IWO") && ele.bkCode <= 2 &&
      (filterEnty.ordDay.compareTo(ele.fromDt) >= 0 && filterEnty.ordDay.compareTo(ele.toDt) <= 0))
  }

  lazy val mdResult = artDcStInfoMap.filter(ele => filterCriteria(ele))
  
  
  
  
  lazy val mdResultGrp = artDcStInfoMap.groupBy(_.avg).map(ele => (ele._1, ele._2.map(_.vkBdlNr).distinct.to[ListBuffer]))

  /**get article list from In memory */
  def getMDArticleList() = {
    /** Get the In Memory Article Information */
    var mdArtList = ListBuffer[ArticleInfoEntity]()
    try {
      mdArtList = ListBuffer().++=(RootApp.proxyMD.getArticleInfoMap(filterEnty.ordDay).values.toList).filter(_.eksg == filterEnty.puar)
      if (filterEnty.projektID != 0) mdArtList = mdArtList.filter(_.projId == filterEnty.projektID)
    } catch {
      case e: Exception => {
        log.debug("In Memory Article  Failed:", e)
        throw new Exception("In memory data not loaded.Please contact Administrator...")
      }
    }
    log.debug(" In Memory Article  size:" + mdArtList.size)
    mdArtList
  } //end of getMDArticleList

  def getInMemeoryArticles() = {
    var artDCList = ListBuffer[VKPMFlatEntity]()
    try {
      var artMD = getMDArticleList()

      /**Filtered artikels based on the  article NUmber */
      if (filterEnty.artNo != null && filterEnty.artNo != "" && artMD.size > 0) artMD = getArtBsdOnArtNoSearch4Flat(filterEnty.artNo, artMD)
      
       /**Filtered artikels based on the  variant NUmber */
      if (filterEnty.varNo != null && filterEnty.varNo != "" && artMD.size > 0) artMD = getArtBsdOnVarNoSearch4Flat(filterEnty.varNo, artMD)

      /**Filtered article based on the  artDesc */
      if (filterEnty.artDesc != null && !filterEnty.artDesc.equals("") && artMD.size > 0) artMD = getArtBsdOnArtDescSearch4Flat(filterEnty.artDesc, artMD)
	  
	  /**Filtered article based on the  merchGrp */
      if (filterEnty.merchGrp != null && !filterEnty.merchGrp.equals("") && artMD.size > 0) artMD = getArtBsdOnMerchandiseGroupSearch4Flat(filterEnty.merchGrp, artMD)	
	 
      /**Filtered article based on the  sgNo */
      if (filterEnty.sgNo != null && !filterEnty.sgNo.equals("") && artMD.size > 0) artMD = getArtBsdOnSGNoSearch4Flat(filterEnty.sgNo, artMD)
      val dcList = filterEnty.dcList.map(_.toInt).toList
      artDCList = artMD.flatMap(ele =>
        transformToArtEntities(ele.artno.toInt, ele.varno, ele.gbno, dcList, (if (ele.additionalArtInfo.assortType == 2) 1 else 0)))
        
    } catch {
      case e: Exception => log.error("getInMemeoryArticles failed to load the articles", e)
    }
    artDCList
  }
  
  
  def getRepeatedArticles(avbpList:ListBuffer[VKPMFlatEntity],artList:ListBuffer[VKPMFlatEntity])={
     
      var artEntityListWithVKGeb = ListBuffer[VKPMFlatEntity]()
      try{
      
      artEntityListWithVKGeb.++=(avbpList)
    
    avbpList.foreach(ele=>{  
        var artID = ArtVarGeb(ele.artNr,ele.varNr,ele.gebiNr)
          var li = artList.filter(aEle => { aEle.avg.equals(artID) && aEle.dcNr==ele.dcNr })
          
        if(li.size>0){
          
          artList.-=(li.head)
          
        }   
    })
    
    artEntityListWithVKGeb.++=(artList)
    
      }
      catch {
        case e: Exception=>log.error("getRepeatedArticles failed to load the articles ",e)
      }
      finally{
        
      }
  artEntityListWithVKGeb  
  }

  /*TO remove the repeated articles*/
  def getRepeatedArticles4noStock(avbpList: ListBuffer[VKPMFlatEntity], artList: ListBuffer[VKPMFlatEntity]) = {
    var artEntityListWithVKGeb = ListBuffer[VKPMFlatEntity]()
    try {
      artEntityListWithVKGeb.++=(artList)
      avbpList.foreach(ele => {
        var artID = ArtVarGeb(ele.artNr, ele.varNr, ele.gebiNr)
        var li = artList.filter(aEle => { aEle.avg.equals(artID) && aEle.dcNr == ele.dcNr })
        if (li.size == 0) {
          artEntityListWithVKGeb.+=(ele)
        }
      })
    } catch {
      case e: Exception => log.error("getRepeatedArticles4noStock failed to load the articles ", e)
    } finally {
    }
    artEntityListWithVKGeb
  }
 
  def insertTempArtVarGebi( artDCMap: Map[(Int, Int, Int), ListBuffer[VKPMFlatEntity]],con:Connection)={
      var  prstIns = con.prepareStatement("insert into ZB_TEMP_ARTVARGEBI (art_nr,var,gebi_nr ) values( ?,?,? )")
    try {
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
          artDCMap.foreach(liEle => {
          prstIns.setInt(1, liEle._1._1)
          prstIns.setInt(2, liEle._1._2)
          prstIns.setInt(3, liEle._1._3)       
          prstIns.addBatch()                 
          })        

        log.debug("Start  executeBatch for ZB_TEMP_ARTVARGEBI...Call=>"+System.currentTimeMillis())
        prstIns.executeBatch()  // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
        log.debug("End  executeBatch for  ZB_TEMP_ARTVARGEBI ...Call=>"+System.currentTimeMillis())
        
  }catch {
      case e: Exception => log.error("insertTempArtVarGebi call failed", e)

    } finally {
      if(prstIns!=null)prstIns.close
    } 
  }
  

  /**To get selling price articles list from DB*/
  def getVKPMArtList() = {
    var artEntityList = ListBuffer[VKPMArticleEntity]()
    var artEntityListWithVKGeb = ListBuffer[VKPMFlatEntity]()
    var artEntityListW = ListBuffer[VKPMFlatEntity]()
    val con = RootApp.datasource.getConnection
    try {
      /** To get the avbp for today valid articles */
     
      log.info("Start of currDayystock for articles list.." + System.currentTimeMillis())
      val currDayystock =  getNNEK4CurrentDelDay(con)
      log.info("End of currDayystock for articles list.." + System.currentTimeMillis()) 
      log.info("Start of getAVBPArtList for articles list.." + System.currentTimeMillis())
      val orginalList=getAVBPArtList(con)
      log.info("End of getAVBPArtList for articles list.." + System.currentTimeMillis())
      if (filterEnty.isAllArticles) {
        log.info("Start of getInMemeoryArticles for articles list.." + System.currentTimeMillis())
        val inMem = getInMemeoryArticles()
        log.info("End of getInMemeoryArticles for articles list.." + System.currentTimeMillis())
        log.info("Start of getRepeatedArticles for articles list.." + System.currentTimeMillis())
        artEntityListW = getRepeatedArticles(orginalList, inMem)
        log.info("End of getRepeatedArticles for articles list.." + System.currentTimeMillis())
      } else {
        artEntityListW= orginalList
      }   
      log.info("Start of avbp for articles list.." + System.currentTimeMillis())
      val avbpArtList =  artEntityListW.flatMap(getArtEntitesWithVkGebiNr(_,mdResultGrp, con))
      log.info("End of avbp for articles list.." + System.currentTimeMillis()) 
                 
      /** To transform the avbp articles list to VKPM articles list */
      log.info("Start of  getArtEntites list.." + System.currentTimeMillis())     
      if (avbpArtList.size > 0) artEntityList = getArtEntites(avbpArtList, con)
      log.info("End of  getArtEntites list.." + System.currentTimeMillis())
      
      /**To set the minimum valid Date  to the articles*/   
      log.info("Start of  setMinimumValidDate list.." + System.currentTimeMillis())
      if (artEntityList.size > 0) setMinimumValidDate(artEntityList)
      log.info("Start of  setMinimumValidDate list.." + System.currentTimeMillis())
      /** To set the articles desc and var desc to the articles list */
      log.info("Start of  setArticleInfo list.." + System.currentTimeMillis())
      if (artEntityList.size > 0) setArticleInfo(artEntityList, con)
      log.info("Start of  setArticleInfo list.." + System.currentTimeMillis())
      
            
      /** To set the packaging Type to the articles list */
      log.info("Start of  setPackageType list.." + System.currentTimeMillis())
      if (artEntityList.size > 0) setPackageType(artEntityList, con)
      log.info("Start of  setPackageType list.." + System.currentTimeMillis())
     
      /**Filtered artikels based on the  article NUmber */
      if(filterEnty.artNo != null && filterEnty.artNo != "" && artEntityList.size > 0) artEntityList = getArtBsdOnArtNoSearch(filterEnty.artNo, artEntityList)

      /**Filtered article based on the  artDesc */
      if (filterEnty.artDesc != null && !filterEnty.artDesc.equals("") && artEntityList.size > 0) artEntityList = getArtBsdOnArtDescSearch(filterEnty.artDesc, artEntityList)
	  
	  /**Filtered article based on the  MerchandiseGroup */
      if (filterEnty.merchGrp != null && !filterEnty.merchGrp.equals("") && artEntityList.size > 0) artEntityList = getArtBsdOnMerchandiseGroupSearch(filterEnty.merchGrp, artEntityList)
	  
      /**Filtered artikels based on the  sgNo NUmber */
      if(filterEnty.sgNo != null && filterEnty.sgNo != "" && artEntityList.size > 0) artEntityList = getArtBsdOnSGNoSearch(filterEnty.sgNo, artEntityList)
      
      //ufm-500 defect 
      log.info("Start of  setPriceNLogcost4StoreArtEntities list.." + System.currentTimeMillis())
      // if (artEntityList.size > 0) setPriceNLogcost4StoreArtEntities(artEntityList, con)
      log.info("Start of  setPriceNLogcost4StoreArtEntities list.." + System.currentTimeMillis())

      log.info("Start of  setPrice4StoreArtEntities list.." + System.currentTimeMillis())
      if (artEntityList.size > 0) setPrice4StoreArtEntities(artEntityList, con)
      log.info("Start of  setPrice4StoreArtEntities list.." + System.currentTimeMillis())

       log.info("Start of  setLogCostDCArtEntities list.." + System.currentTimeMillis())
       if (artEntityList.size > 0) setLogCostDCArtEntities(artEntityList, con)
       log.info("Start of  setLogCostDCArtEntities list.." + System.currentTimeMillis())
      
      /*log.info("Start setting  VK prices  ...Call=> " + System.currentTimeMillis())
      if(artEntityList.size > 0) {setVKPrice(artEntityList, con)}
      log.info("setting  VK prices completed ...Call=> " + System.currentTimeMillis())*/
      
      artEntityList.map(_.evaluteArtEntity(true, true))
    } catch {
      case e: Exception => log.error("getVKPMArtList call failed", e)

    } finally {
      if (con != null) con.close
    }

    artEntityList
  }

  def getArtEntitesWithVkGebiNr(flatEntity: VKPMFlatEntity, mdArtVkGebiMap: Map[ArtVarGeb, ListBuffer[Int]], con: Connection): ListBuffer[VKPMFlatEntity] = {
    //var artMD: ListBuffer[ArticleInfoEntity] = getMDArticleList
    var (originalSubSysNr, originalGebi) = getSubsysAndGebiNr(flatEntity, flatEntity.vkGebiNr, con)
    mdArtVkGebiMap.get(flatEntity.avg) match {
      case Some(x) => x.map(ele => {
        if (flatEntity.vkGebiNr == ele) {
          val entity = flatEntity.copy(avbp = flatEntity.avbp * originalGebi)
          if( entity.avbp==0) entity.weightedRatio_=(0)else  entity.weightedRatio_=(entity.avnnek / entity.avbp)
          entity.vkGebiNr_=(ele)
          entity.subSysNr_=(originalSubSysNr)
          entity.gebi_=(originalGebi)
          entity
        } else {
          val (subSysNr, gebi) = (getSubsysAndGebiNr(flatEntity, ele, con))
          val result = flatEntity.copy(avbp = flatEntity.avbp * gebi, avnnek = (flatEntity.avnnek * gebi) / originalGebi)
           if( result.avbp==0) result.weightedRatio_=(0)else  result.weightedRatio_=(result.avnnek / result.avbp)
          result.subSysNr_=(subSysNr)
          result.vkGebiNr_=(ele)
          result.gebi_=(gebi)
          result
        }

      })
      case None => ListBuffer.empty
    }
  }

  /**
   * Here we get subsysNr and gebiNr based on Vk_Gebi_Nr
   * based on gebi we calculate avbp,  weightedRatio, avnnek
   */
  def getSubsysAndGebiNr(flatEnty: VKPMFlatEntity,  vkGebiNr: Int, con: Connection, vl_HierLfd: Int = RootApp.vl_HierLfd): (Int, Int) = {
    var prst: PreparedStatement = null
    var rs: ResultSet = null
    var result: VKPMFlatEntity = null
    var gebi: Int = 1
    var subSys: Int = 0
    try {
      prst = con.prepareStatement(subsysAndGebi)
      prst.setInt(1, vl_HierLfd)
      prst.setInt(2, flatEnty.artNr)
      prst.setInt(3, flatEnty.varNr)
      prst.setInt(4, vkGebiNr)
      rs = prst.executeQuery()
      while (rs.next) {
        gebi = (rs.getInt("gebi")) match {
          case 0 => 1
          case _ => rs.getInt("gebi")
        }
        subSys = rs.getInt("subsys_art_nr")
        /*val resultEnty = flatEnty.copy(avbp = flatEnty.avbp * gebi, weightedRatio = flatEnty.weightedRatio * gebi, avnnek = flatEnty.avnnek * gebi)
        resultEnty.subSysNr_=(rs.getInt("subsys_art_nr"))
        resultEnty.vkGebiNr_=(flatEnty.vkGebiNr)
        result = resultEnty*/
      }
      if (rs != null) rs.close()
    } catch {
      case sqlE: SQLException => log.error(" setSubsysAndGebiNr failed :", sqlE)
      case e: Exception       => log.error(" setSubsysAndGebiNr failed :", e)
    } finally {
      if (prst != null) prst.close()
    }
    (subSys, gebi)
  }// end of getSubsysAndGebiNr
  
  
  
  
  def getNNEK4CurrentDelDay(con:Connection)={
    var pStmt: PreparedStatement = null
    var result= 0
    try {  
      pStmt = con.prepareStatement(nNekCurrDateQuery)
      result = pStmt.executeUpdate()
      log.info("No of records  inserted are :"+result)
    } catch {
      case sqlE: SQLException => {
        log.error("getNNEK4CurrentDelDay is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("getNNEK4CurrentDelDay operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
    }
    result   
  }
  
  
 def getInMemoryData(con:Connection)={  
    var pStmt: PreparedStatement = null
    var result= 0
    try {
      pStmt = con.prepareStatement(inMemoryQuery)
      result = pStmt.executeUpdate()
      log.info("No of records  inserted are :"+result)
    } catch {
      case sqlE: SQLException => {
        log.error("inMemoryQuery is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("inMemoryQuery operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
    }
    result   
  }
   
 def prepareEntities(str:String):List[(ArtVarGeb, List[String])]={
     
   val artDCEntites=str.split(",")
   
   val strr=artDCEntites.toList.map(ele=>ele.split("&")).map(mm=>(mm(0).split(":"),mm(1).split(":"))).map(nmt=>(ArtVarGeb(nmt._1(0).toInt,nmt._1(1).toInt,nmt._1(2).toInt),nmt._2.toList))
   
  strr 
 }
 
  /**To get average buying price of the article list */
  def getAVBPArtList(con:Connection) = {
    var artList = ListBuffer[VKPMFlatEntity]()
    try {
      val (artAVBPQuery, paramList) = RootApp.considerMDLSPrice(filterEnty.puar) match {      
        case true  => (VKPMArtPriceGlue.mdlsArtAVBPQuery(filterEnty), (eksgId :: eksgId :: Nil))
        case false => (VKPMArtPriceGlue.ufmArtAVBPQuery(filterEnty), (eksgId :: eksgId :: Nil))
      }
      log.info("vkpm avbp price query " + artAVBPQuery)
      log.info("vkpm avbp price query start:" + System.currentTimeMillis())
      artList.++=(_load(artAVBPQuery, paramList))  
      log.info("vkpm avbp price query end:" + System.currentTimeMillis())
      if (filterEnty.dcList.size > 0) artList = artList.filter(ele => filterEnty.dcList.contains(ele.dcNr.toString))
      if (filterEnty.isFromSTAS || filterEnty.isFromSA) {
        try {
          val artListWithDC = prepareEntities(filterEnty.paramNaviMap)
          artListWithDC.foreach { art =>
            if (filterEnty.isFromSTAS || filterEnty.isFromSA || (!checkIfStockExists(art._1.artNo, art._1.varNo, art._1.gebNo, con))) {
              val typ = if (filterEnty.isFromSTAS) 1 else 0
              val dcList = art._2.map(_.toInt)
              val noStockList = transformToArtEntities(art._1.artNo.toInt, art._1.varNo.toInt, art._1.gebNo, dcList, 1)
              val navigatedArtList = getRepeatedArticles4noStock(noStockList, artList)
              artList.clear()
              artList.++=(navigatedArtList)
            }
          }
          if (filterEnty.dcList.size > 0) artList = artList.filter(ele => filterEnty.dcList.contains(ele.dcNr.toString))
        } catch {
          case e: Exception => log.error("error in prepareEntities for navigatedArticles ", e)
        }
      }
    } catch {
      case e: Exception => log.error("getAVBPArtList   failed ", e)
    }
    artList
  }
  
  def transformToArtEntities(art_Nr: Int, variant: Int, gebi_Nr: Int, dcList: List[Int], assortType: Int) = {
    val avbpList: ListBuffer[VKPMFlatEntity] = new ListBuffer[VKPMFlatEntity]()
    try {
      avbpList ++= dcList.map(ele => {
        var artID = ArtVarGeb(art_Nr, variant, gebi_Nr)
        var li = mdResult.filter(artDcStTreeTnty => { artDcStTreeTnty.avg.equals(artID) && artDcStTreeTnty.dcId == ele })
        val vk_gebi = if (li.size > 0) {
          li.head.vkBdlNr
        } else {
          gebi_Nr
        }
        val enty = VKPMFlatEntity(art_Nr,
          variant,
          gebi_Nr,
          ele,
          0,
          assortType,
          0,
          vk_gebi)
        enty
      })
    } catch {
      case e: Exception => log.info("error while transformToArtEntities ", e)
    }
    avbpList
  }
  
 def checkIfStockExists(art_Nr:Int,variant:Int,gebi_Nr:Int,con:Connection):Boolean={
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var isRecordExisits = false
    try {
      pStmt = con.prepareStatement("select * from zb_temp_artvargebi_xd where art_nr=? and var =? and gebi_nr=?")
      pStmt.setInt(1, art_Nr)
      pStmt.setInt(2, variant)
      pStmt.setInt(3, gebi_Nr)
      rs = pStmt.executeQuery()
      if (rs.next()) {
       isRecordExisits=true
      }
    } catch {
      case sqlE: SQLException => {
        log.error("checkIfStockExists is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("checkIfStockExists operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      //if (con != null) con.close
    }
    isRecordExisits
 }
  

  /** Transform the avbp articles list to VKPM articles list */
  def getArtEntites(avbpArtList: ListBuffer[VKPMFlatEntity], con: Connection): ListBuffer[VKPMArticleEntity] = {

    val articleList = ListBuffer[VKPMArticleEntity]()
    try {
      val storesList: ListBuffer[Int] = if (filterEnty.storeGroupId != 0) getGroupStores4GroupId(con) else ListBuffer.empty
         
     val dateMap: HashMap[(Int,Int,Int,Int,Int),(java.util.Date,Int)]=getDateMap(con)
     val storeMap: HashMap[(Int,Int),(java.util.Date)] =getStoreDateMap(con)
      val vkpmArtKey = (adsEnty: VKPMFlatEntity) => {
        val vkpmArtEnty = VKPMArticleEntity(adsEnty.artNr, adsEnty.varNr, adsEnty.gebiNr, adsEnty.vkGebiNr, 0)
        vkpmArtEnty.subSysNr_=(adsEnty.subSysNr)
        vkpmArtEnty.gebi_=(adsEnty.gebi)  //UFM-249
        vkpmArtEnty
      }

      val vkpmDCKey = (adsEnty: VKPMFlatEntity) => {val dcEntity=VKPMDCEntity(ArtVarGeb(adsEnty.artNr, adsEnty.varNr, adsEnty.gebiNr),  adsEnty.vkGebiNr, adsEnty.dcNr, adsEnty.avbp, adsEnty.weightedRatio, adsEnty.avnnek)
        
        
        if(dateMap.isDefinedAt((dcEntity.avg.artNo,dcEntity.avg.varNo,dcEntity.avg.gebNo,dcEntity.vkGebiNr,dcEntity.dcnr))){
      val date=dateMap.get((dcEntity.avg.artNo,dcEntity.avg.varNo,dcEntity.avg.gebNo,dcEntity.vkGebiNr,dcEntity.dcnr)).get
      if(date!=null)
        dcEntity.dcValidTillInt_=(date._1)
        dcEntity.priceId=date._2
        }
        dcEntity
      }

      val vkpmStKey = (adsEnty: ArtDCStoreTreeEntity, dcEntity: VKPMDCEntity) => {

       var sid = 0
       var sname = ""
       val tamp = storeHierLfdMap.find(_._1==adsEnty.hierLfd)
       if(!tamp.isEmpty)
       {
         sid=tamp.get._2
         sname=tamp.get._3 
       }

        var date=if(storeMap.isDefinedAt((dcEntity.priceId,adsEnty.hierLfd)))storeMap.get((dcEntity.priceId,adsEnty.hierLfd)).get else DateUtil.infiniteUtilDate
       VKPMStoreEntity(adsEnty.avg,adsEnty.dcId, sid, sname, adsEnty.hierLfd, dcEntity.vkGebiNr, dcEntity.avbp, dcEntity.weightedRatio, dcEntity.avnnek,date)
      }
      def artFun = (artList: ListBuffer[VKPMFlatEntity]) => artList.groupBy(vkpmArtKey(_)).map(ele => { 
        val enty = artDcFun(ele._1, ele._2);
        if (enty.dcList.size > 0)
          articleList.+=(enty) 
          })

      def artDcFun = (artEntity: VKPMArticleEntity, artDcStoreList: ListBuffer[VKPMFlatEntity]) => {
        artDcStoreList.groupBy(vkpmDCKey(_)).map(ele => { 
          val dcEnty = artDcStFun(ele._1, ele._2); 
          if (dcEnty.storeList.size > 0)
            artEntity.dcList.+=(dcEnty) });
        artEntity
      }

      def artDcStFun = (dcEntity: VKPMDCEntity, artDcStoreList: ListBuffer[VKPMFlatEntity]) => {
        if (filterEnty.storeGroupId != 0) { 
          dcEntity.storeList.++=(mdResult.filter(ele => ele.avg == dcEntity.avg && ele.dcId == dcEntity.dcnr && storesList.contains(ele.hierLfd)).groupBy(vkpmStKey(_, dcEntity)).keySet);
          dcEntity }
        else { 
          
          val fr=mdResult.filter(ele => ele.avg == dcEntity.avg )
        val dd=  mdResult.filter(ele => ele.avg == dcEntity.avg && ele.dcId == dcEntity.dcnr)
          dcEntity.storeList.++=(mdResult.filter(ele => ele.avg == dcEntity.avg && ele.dcId == dcEntity.dcnr).groupBy(vkpmStKey(_, dcEntity)).keySet); 
          dcEntity }
      }

      /**To transform the flat entities into art dc store entity list*/
      artFun(avbpArtList)
    } catch {
      case sqlEx: SQLException => log.error("getArtEntites failed ", sqlEx)
      case ex: Exception       => log.error("getArtEntites failed ", ex)
    }
    articleList

  }

  /**To set the existing price information into system*/
  def setPriceNLogcost4StoreArtEntities(artList: ListBuffer[VKPMArticleEntity], con: Connection) = {
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {
      con.setAutoCommit(false)
      prstIns = con.prepareStatement("insert into zb_temp_artvargebi_supp (art_nr,var ,gebi_nr,LIEF_NR,HIER_LFD) values( ?,?,?,?,? )")
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      val dcEntityList = artList.flatMap(_.dcList)
      val dcEntityListMap = artList.flatMap(_.dcList).groupBy(ele => (ele.avg.artNo, ele.avg.varNo, ele.vkGebiNr, ele.dcnr))
      artList.flatMap(_.dcList).flatMap(_.storeList).foreach(ele => {
        prstIns.setInt(1, ele.avg.artNo)
        prstIns.setInt(2, ele.avg.varNo)
        prstIns.setInt(3, ele.vkGebiNr)
        prstIns.setInt(4, ele.dcnr)
		    prstIns.setInt(5, ele.hierlfd)
        prstIns.addBatch()
      }) //end of foreach

      log.info("Start  executeBatch for zb_temp_artvargebi_supp...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.info("End  executeBatch for  zb_temp_artvargebi_supp ...Call=>" + System.currentTimeMillis())
      prstIns.clearParameters()
      log.info("Query for preparedArtInfo:" + priceNLogQry)
      prst = con.prepareStatement(priceNLogQry)
      prst.setInt(1, RootApp.vl_HierLfd)
      prst.setInt(2, eksgId)
      prst.setInt(3, RootApp.vl_HierLfd)
      log.info("Start  getStorePrice ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.info("End  getStorePrice ...  Call=>" + System.currentTimeMillis())
      log.info("before resultSet of pricesetting :" + System.currentTimeMillis())
      while (rs.next()) {
        val artNr = rs.getInt("art_nr")
        val varNr = rs.getInt("var")
        val vkGebiNr = rs.getInt("gebi_nr")
        val dcNr = rs.getInt("dc")
        val dcId = rs.getInt("artId")
        val storeId = rs.getInt("storeId")
        val status = rs.getString("status")
        val todayNsp = rs.getFloat("today_nsp")
        val currNsp = rs.getFloat("curent_nsp")
        var nsp = rs.getFloat("nsp")
        val markSign = rs.getInt("marksign")
        val valueIndicator = rs.getInt("valIndicator")
        val logCost = rs.getFloat("logcost")
        if(nsp == 0){
         (currNsp == 0) match {
           case true => nsp 
           case false => nsp = currNsp
         }
        }
          
        val hierLfd = rs.getInt("hier_lfd")
        /* Prepare the article id, which will be used as unique key */
        val artID = (artNr, varNr, vkGebiNr, dcNr)
        dcEntityListMap.contains(artID) match {
          case true => {   
            val dcEntity = dcEntityListMap.get(artID).get.head
            dcEntity.dcId = dcId
            val storeMap = dcEntity.storeList.groupBy(_.hierlfd)
            storeMap.contains(hierLfd) match {
              case true  => { val stEnty = storeMap.get(hierLfd).get.head; stEnty._nsp = nsp; stEnty.todayNSP = todayNsp; stEnty.currNSP = currNsp; stEnty.storeId = storeId; stEnty.status = status }
              case false =>
            }  
            dcEntityListMap.get(artID).get.foreach(dcEnty => {
              val cost = (if (markSign == 2) 1 else -1) * (valueIndicator match {
                case 1 => logCost
                case 2 => UFMUtils.Round(((logCost * dcEnty.avbp) / 100), 2)
              })
              dcEnty.logCost = cost
              dcEnty.storeList.foreach { ele => ele.logCost = cost }
            })
          
          } case false => {}
        }
      } //end of while
      log.info("After resultSet of pricesetting :" + System.currentTimeMillis())
      con.commit
    } catch {
      case sqlE: SQLException => {
        log.error("setPriceNLogcost4StoreArtEntities () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
        log.error("setPriceNLogcost4StoreArtEntities() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      //if (rsForMD != null) rsForMD.close()
      if (prst != null) prst.close()
      //if (prstForMD != null) prstForMD.close()
      if (prstIns != null) prstIns.close()
    } //end of try

  } //end of setPrice4StoreArtEntities
  
  /**To set the existing price information into system*/
  def setPrice4StoreArtEntities(artList: ListBuffer[VKPMArticleEntity], con: Connection) = {
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {
      con.setAutoCommit(false)
      prstIns = con.prepareStatement("insert into zb_temp_artvargebi_supp (art_nr,var ,gebi_nr,LIEF_NR,HIER_LFD) values( ?,?,?,?,? )")
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      val dcEntityList = artList.flatMap(_.dcList)
      val dcEntityListMap = artList.flatMap(_.dcList).groupBy(ele => (ele.avg.artNo, ele.avg.varNo, ele.vkGebiNr, ele.dcnr))
      artList.flatMap(_.dcList).flatMap(_.storeList).foreach(ele => {
        prstIns.setInt(1, ele.avg.artNo)
        prstIns.setInt(2, ele.avg.varNo)
        prstIns.setInt(3, ele.vkGebiNr)
        prstIns.setInt(4, ele.dcnr)
        prstIns.setInt(5, ele.hierlfd)
        prstIns.addBatch()
      }) //end of foreach

      log.info("Start  executeBatch for zb_temp_artvargebi_supp...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.info("End  executeBatch for  zb_temp_artvargebi_supp ...Call=>" + System.currentTimeMillis())
      prstIns.clearParameters()
      log.info("Query for preparedArtInfo:" + getStorePrice)
      prst = con.prepareStatement(getStorePrice)
      prst.setInt(1, eksgId)
      log.info("Start  getStorePrice ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.info("End  getStorePrice ...  Call=>" + System.currentTimeMillis())
      log.info("before resultSet of pricesetting :" + System.currentTimeMillis())
      while (rs.next()) {
        val artNr = rs.getInt("art_nr")
        val varNr = rs.getInt("var")
        val vkGebiNr = rs.getInt("gebi_nr")
        val dcNr = rs.getInt("dc")
        val dcId = rs.getInt("artId")
        val storeId = rs.getInt("storeId")
        val status = rs.getString("status")
        val todayNsp = rs.getFloat("today_nsp")
        val currNsp = rs.getFloat("curent_nsp")
        var nsp = rs.getFloat("nsp")
        if(nsp == 0){
         (currNsp == 0) match {
           case true => nsp 
           case false => nsp = currNsp
         }
        }
          
        val hierLfd = rs.getInt("hier_lfd")
        /* Prepare the article id, which will be used as unique key */
        val artID = (artNr, varNr, vkGebiNr, dcNr)
        dcEntityListMap.contains(artID) match {
          case true => {
            val dcEntity = dcEntityListMap.get(artID).get.head
            dcEntity.dcId = dcId
            val storeMap = dcEntity.storeList.groupBy(_.hierlfd)
            storeMap.contains(hierLfd) match {
              case true  => { val stEnty = storeMap.get(hierLfd).get.head; stEnty._nsp = nsp; stEnty.todayNSP = todayNsp; stEnty.currNSP = currNsp; stEnty.storeId = storeId; stEnty.status = status }
              case false =>
            }
          } case false => {}
        }

      } //end of while
      log.info("After resultSet of pricesetting :" + System.currentTimeMillis())
    //  con.commit
    } catch {
      case sqlE: SQLException => {
         con.rollback()
        log.error("setPrice4StoreArtEntities () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
         con.rollback()
        log.error("setPrice4StoreArtEntities() failed:", e)
        throw e
      }
    } finally {
      if (rs != null) rs.close()
      //if (rsForMD != null) rsForMD.close()
      if (prst != null) prst.close()
      //if (prstForMD != null) prstForMD.close()
      if (prstIns != null) prstIns.close()
    } //end of try

  } //end of setPrice4StoreArtEntities

  /*setting logCost for all articles*/
  def setLogCostDCArtEntities(artList: ListBuffer[VKPMArticleEntity], con: Connection) = {
    var prst: PreparedStatement = null
    var prstIns: PreparedStatement = null
    var rs: ResultSet = null
    try {
    //  con.setAutoCommit(false)
      //prstIns = con.prepareStatement("insert into zb_temp_artvargebi_supp (art_nr,var ,gebi_nr,LIEF_NR ) values( ?,?,?,? )")
      /**
       * Inserting filtered artikels into temp table and
       * joining with the artikel supplier master data tables
       */
      val dcEntityListMap = artList.flatMap(_.dcList).groupBy(ele => (ele.avg.artNo, ele.avg.varNo, ele.dcnr))
      /*artList.flatMap(_.dcList).foreach(ele => {
        prstIns.setInt(1, ele.avg.artNo)
        prstIns.setInt(2, ele.avg.varNo)
        prstIns.setInt(3, ele.vkGebiNr)
        prstIns.setInt(4, ele.dcnr)
        prstIns.addBatch()
      }) //end of foreach
*/
      /*log.info("Start  executeBatch for zb_temp_artvargebi_supp...Call=>" + System.currentTimeMillis())
      prstIns.executeBatch() // insert  art var gebi into  temp table ZB_TEMP_ARTVARGEBI
      log.info("End  executeBatch for  zb_temp_artvargebi_supp ...Call=>" + System.currentTimeMillis())
      prstIns.clearParameters()*/
      log.info("Query for preparedArtInfo:" + getLogCost)
      prst = con.prepareStatement(getLogCost)
      prst.setInt(1, RootApp.vl_HierLfd)
      val countryCheck = getLogCostCountryCheck
      if(countryCheck == 128){
        prst.setInt(2, 16)
      }
      else{
        prst.setInt(2, 12)
      }
      log.info("Start  getLogCost ...Call=>" + System.currentTimeMillis())
      rs = prst.executeQuery()
      log.info("End  getLogCost ...  Call=>" + System.currentTimeMillis())
      while (rs.next()) {
        val artNr = rs.getInt("art_nr")
        val varNr = rs.getInt("var")
        val dcNr = rs.getInt("lief_nr")
        val markSign = rs.getInt("marksign")
        val valueIndicator = rs.getInt("valIndicator")
        val logCost = rs.getFloat("logcost")
        val artID = (artNr, varNr, dcNr)
        dcEntityListMap.contains(artID) match {
          case true => {
            dcEntityListMap.get(artID).get.foreach(dcEnty => {
              val cost = (if (markSign == 2) 1 else -1) * (valueIndicator match {
                case 1 => logCost
                case 2 => UFMUtils.Round(((logCost * dcEnty.avbp) / 100), 2)
              })
              dcEnty.logCost = cost
              dcEnty.storeList.foreach { ele => ele.logCost = cost }
            })
          }
          case false => {}
        }
      }
      log.info("after resultSet of LogCost setting: " + System.currentTimeMillis())
      con.commit
    } catch {
      case sqlE: SQLException => {
        con.rollback()
        log.error("setLogCostDCArtEntities () falied :", sqlE)
        throw sqlE
      }
      case e: Throwable => {
         con.rollback()
        log.error("setLogCostDCArtEntities() failed:", e)
        throw e
      }
    } // end of catch
    finally {
      if (rs != null) rs.close()
      if (prst != null) prst.close()
      if (prstIns != null) prstIns.close()
    } //end of try
  } //end of setLogCostDCArtEntities

  //Country check for logcost
  def getLogCostCountryCheck(): Int = {
    val con = RootApp.datasource.getConnection
    var pStmt: PreparedStatement = null
    var pt = 0
    var rs: java.sql.ResultSet = null
    try {
      pStmt = con.prepareStatement(getLogCostCountryLevelCheck)

      rs = pStmt.executeQuery()
      while (rs.next()) {
        pt = rs.getInt("n_value")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getLogCostCountryCheck() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()
      if (pStmt != null) pStmt.close()
    }
    pt
  } //end of getLogCostCountryCheck
  
  /**
   * To Save the sales price information into ZB_PRICE/ZB_PRICE_DETAILS tables
   */
  def savePriceInfo(dcList: ListBuffer[VKPMDCEntity]) = {
    val con = RootApp.datasource.getConnection
    var result = 0
    try {
      val addDCList = dcList.filter(_.dcId == 0)
      val updateList = dcList.filter(_.dcId != 0)
      // insert DC records info details
      insertDCRecord(addDCList, con)
      // Insert/ update store price info details
      updatePriceRecord(updateList, con)
      result=1
    } catch {
      case sql: SQLException =>
        log.error(" error occured in savePriceInfo details", sql); throw sql
      case e: Exception => log.error(" error occured in savePriceInfo details", e); throw e
    } finally {
      if (con != null) con.close()
    }
    result
  }

  /**
   * To insert/update the store sales price information in ZB_PRICE_DETAILS table
   */
  def updatePriceRecord(dcList: ListBuffer[VKPMDCEntity], con: Connection) {
    var prstUpd4Store: PreparedStatement = null
    var prstIns4Store: PreparedStatement = null
    try {
      prstIns4Store = con.prepareStatement(insertStoreRecordQry)
      prstUpd4Store = con.prepareStatement(updateStorePriceQry)
      dcList.foreach(ele => {
        ele.storeList.filter(_.changeType == StateChangeType.UPDATE).foreach(stEntity => {
          if (stEntity.storeId != 0) {
            prstUpd4Store.setFloat(1, stEntity.nsp)
            prstUpd4Store.setString(2, RootAppConstants.NEW)
            prstUpd4Store.setString(3, filterEnty.userId)
            prstUpd4Store.setDate(4, DateUtil.toSqlDate(stEntity._storeValidTill))
            prstUpd4Store.setInt(5, stEntity.storeId)
            prstUpd4Store.setInt(6, ele.dcId)
            prstUpd4Store.setInt(7, stEntity.hierlfd)

            prstUpd4Store.addBatch()
          } else {
            prstIns4Store.setInt(1, ele.dcId)
            prstIns4Store.setInt(2, stEntity.hierlfd)
            prstIns4Store.setFloat(3, stEntity.nsp)
            prstIns4Store.setString(4, RootAppConstants.NEW)
            prstIns4Store.setString(5, filterEnty.userId)
            prstIns4Store.setString(6, filterEnty.userId)
            prstIns4Store.setDate(7, DateUtil.toSqlDate(stEntity._storeValidTill))
            prstIns4Store.addBatch()
          }
        })
      })
      prstIns4Store.executeBatch()
      prstUpd4Store.executeBatch()
   
    } catch {
      case sql: SQLException =>
        log.error(" error occured in updatePriceRecord", sql); throw sql
      case e: Exception => log.error(" error occured in updatePriceRecord", e); throw e
  
    } finally {
      if (prstUpd4Store != null) prstUpd4Store.close
      if (prstIns4Store != null) prstIns4Store.close
    }
  
  }
  
  
   /*  Update the status  of the each store record */

  def updateStatusAndKeyForStore(storeList: ListBuffer[VKPMStoreEntity], date: String) {
    val con = RootApp.datasource.getConnection
    var prst: PreparedStatement = null
    try {
      prst = con.prepareStatement(updateStatus)
     log.debug("Status update storeList:"+ storeList.filter(_.status == "NEW").size)
      storeList.filter(_.status == "NEW").foreach(ele => {
        prst.setString(1, RootAppConstants.STATUS_EPR)
        prst.setString(2, filterEnty.userId)
        log.debug("USER ID is:" + filterEnty.userId)
        prst.setInt(3, ele.avg.artNo)
        prst.setInt(4, ele.avg.varNo)
        prst.setInt(5, ele.avg.gebNo)
        prst.setInt(6, ele.vkGebiNr)
        prst.setInt(7, ele.dcnr)
        prst.setInt(8, ele.hierlfd)
        prst.addBatch()
      })
     prst.executeBatch()
    
    } catch {
      case sql: SQLException =>
        log.error(" error occured in updateStatusAndKeyForStore", sql); throw sql
      case e: Exception      => log.error(" error occured in updateStatusAndKeyForStore", e); throw e
    } // end of catch
    finally {
      if (prst != null) prst.close()
      if (con != null) con.close()
    } // end of finally

  } // end of updateStatusAndKeyForStore()

  /*
   * set  PT  Info
   */
  def setPackageType(vkOrdInf: ListBuffer[VKPMArticleEntity], con: Connection) = {

    var pStmt: PreparedStatement = null
    try {
      pStmt = con.prepareStatement(ptQry.toString())
      log.debug(" ptQry.toString():" + ptQry.toString())

      vkOrdInf.foreach { ele =>
        val pt = getPT(ele.artNr, ele.vkGebiNr, con, pStmt)
        ele.pt_=(pt)
      }

    } catch {
      case sqlE: SQLException => {
        log.error("setPackageType() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setPackageType() failed:", e)
        throw e
      }
    } finally {
      if (pStmt != null) pStmt.close()
    } //end of finally
  } // end of setPackageType 
  
  
  /*To set the minimum Date*/
  
  
  def setMinimumValidDate(vkOrdInf: ListBuffer[VKPMArticleEntity]) = { 
    try {  
      
       vkOrdInf.foreach { vkpm => {      
       val minimumDate= vkpm.dcList.foreach { vkpmdc => {      
       val minimumDate= vkpmdc.storeList.map(_.storeValidTill).min  
        vkpmdc.dcValidTillInt_=(minimumDate)
        } }
        } }
      
      
     vkOrdInf.foreach { vkpm => {      
       val minimumDate= vkpm.dcList.map(_.dcValidTill).min  
        vkpm.validTill_=(minimumDate)
        } }
    } catch {
      case sqlE: Exception => {
        log.error("setMinimumValidDate() failed:", sqlE)
        throw sqlE
      }
      case e: Exception => {
        log.error("setMinimumValidDate() failed:", e)
        throw e
      }
    }
  } // end of setMinimumValidDate 
  
    /**
   * To get    Margin And ekBuyPrice Info
   */
  def getPT(artNr: Int, gebiNr: Int, con: Connection, pStmt: PreparedStatement): String = {
    var pt = ""
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setDate(1, DateUtil.getCurrentDate())
      pStmt.setInt(2, artNr)
      pStmt.setInt(3, gebiNr)

      rs = pStmt.executeQuery()
      while (rs.next()) {
        pt = rs.getString("pt")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getPT() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    pt
  } //end of getPT
  
  
  
  
  
  
  def getValidTill(artNr: Int, gebiNr: Int, dcNr:Long,variant:Int,vkGebiNr:Int, con: Connection, pStmt: PreparedStatement): String = {
    var pt = ""
    var rs: java.sql.ResultSet = null
    try {
      pStmt.setDate(1, DateUtil.getCurrentDate())
      pStmt.setInt(2, artNr)
      pStmt.setInt(3, gebiNr)

      rs = pStmt.executeQuery()
      while (rs.next()) {
        pt = rs.getString("pt")
      } //end of while
    } catch {
      case e: Exception =>
        log.error(" getPT() falied ", e)
        throw e
    } finally {
      if (rs != null) rs.close()

    }
    pt
  } //end of getPT
  
  
  
  
  
  /**
   * Insert article, DC record in ZB_PRICE table and
   * insert the store price details into in ZB_PRICE_DETAILS table
   */
  def insertDCRecord(dcList: ListBuffer[VKPMDCEntity], con: Connection) {
    var prstIns4DC: PreparedStatement = null
    var prstIns4Store: PreparedStatement = null
    var prstmt: PreparedStatement = null
    var rs: ResultSet = null
    var resultSet: ResultSet = null
    try {
      con.setAutoCommit(false)
      prstIns4Store = con.prepareStatement(insertStoreRecordQry)
      dcList.foreach(ele => {
        var dcId = 0
        var checkDCId = 0
        prstmt = con.prepareStatement(checkDCRecordExist)
        prstmt.setInt(1, ele.avg.artNo)
        prstmt.setInt(2, ele.avg.varNo)
        prstmt.setInt(3, ele.avg.gebNo)
        prstmt.setInt(4, ele.vkGebiNr)
        prstmt.setInt(5, eksgId)
        prstmt.setInt(6, ele.dcnr)
        resultSet = prstmt.executeQuery()
        if (resultSet.next()) checkDCId = resultSet.getInt(1)
        if (checkDCId == 0) {
          rs = con.prepareStatement(getDCRecordIDQry).executeQuery()
          if (rs.next) dcId = rs.getInt(1)
          prstIns4DC = con.prepareStatement(insertDCRecordQry)
          prstIns4DC.setInt(1, dcId)
          prstIns4DC.setInt(2, ele.avg.artNo)
          prstIns4DC.setInt(3, ele.avg.varNo)
          prstIns4DC.setInt(4, ele.avg.gebNo)
          prstIns4DC.setInt(5, ele.dcnr)
          prstIns4DC.setInt(6, eksgId)
          prstIns4DC.setString(7, filterEnty.userId)
          prstIns4DC.setString(8, filterEnty.userId)
          prstIns4DC.setInt(9, ele.vkGebiNr)
          prstIns4DC.execute()
        }
        ele.storeList.filter(_.changeType == StateChangeType.UPDATE).foreach(stEntity => {
          (checkDCId == 0) match {
            case true =>  prstIns4Store.setInt(1, dcId)
            case false =>  prstIns4Store.setInt(1, checkDCId)
          }
          prstIns4Store.setInt(2, stEntity.hierlfd)
          prstIns4Store.setFloat(3, stEntity.nsp)
          // prstIns4Store.setFloat(4, stEntity.currNSP)
          prstIns4Store.setString(4, RootAppConstants.NEW)
          prstIns4Store.setString(5, filterEnty.userId)
          prstIns4Store.setString(6, filterEnty.userId)
          prstIns4Store.setDate(7, DateUtil.toSqlDate(stEntity._storeValidTill))
          prstIns4Store.addBatch()
        })
      })
      prstIns4Store.executeBatch()
      con.commit()
    } catch {
      case sql: SQLException =>
        log.error(" error while inserting DC record", sql); throw sql
      case e: Exception => log.error(" error while inserting DC record", e); throw e        
    } finally {
      if (prstIns4DC != null) prstIns4DC.close
      if (prstIns4Store != null) prstIns4Store.close
      if (prstmt != null) prstmt.close
      if (rs != null) rs.close
      if (resultSet != null) resultSet.close
    }
  }

  /** To set the articles desc and var desc to the articles list */
  def setArticleInfo(artEntityList: ListBuffer[VKPMArticleEntity], con: Connection) = {
    var prst: PreparedStatement = null
    var artMD = ListBuffer[ArticleInfoEntity]()
    try {
      artMD = getMDArticleList
    } catch {
      case e: Exception => {
        log.error("In memory data problem when seting the article information")
        throw e
      }
    }
    artEntityList.foreach(artEntity => {
      val ele = artMD.filter(_.avg == artEntity.avg)
      if (!ele.isEmpty) {
       // artEntity.subSysNr = (if (ele.head.subSysNr != 0) ele.head.subSysNr else 0)
        artEntity.varDesc_=(ele.head.varDescription)
        artEntity.artDesc_=(ele.head.articleDescription)
        /*artEntity.cbb_=(ele.head.cntBundle)
          artEntity.sortText_=(ele.head.sortText)
          artEntity.sizeText_=(ele.head.sizeText)*/
          artEntity.merchGrp_=(ele.head.merchandiseGroup)
		  artEntity.sgNo_= (ele.head.sgNr)
      } else {
        try {
          prst = con.prepareStatement(artInfoQry.toString())
          prst.setInt(1, artEntity.artNr)
          prst.setInt(2, artEntity.varNr)
          prst.setInt(3, artEntity.gebiNr)
          prst.setDate(4, DateUtil.toSqlDate(filterEnty.ordDay))
          prst.setDate(5, DateUtil.toSqlDate(filterEnty.ordDay))
          prst.setDate(6, DateUtil.toSqlDate(filterEnty.ordDay))
          val rs = prst.executeQuery()
          while (rs.next) {
            artEntity.artDesc = (rs.getString("artDesc"))
            artEntity.varDesc = (rs.getString("varDesc"))
          } // end of while loop
          if (rs != null) rs.close()
        } catch {
          case sqlE: SQLException => {
            log.error("setArticleInfo  failed:", sqlE)
            throw sqlE
          }
          case e: Throwable => {
            log.error("setArticleInfo  failed:", e)
            throw e
          }
        } finally {
          if (prst != null) prst.close()
        } //end of try
      }// end of else
    })// end of foreach
  }// end of setArticleInfo

  def getGroupStores4GroupId(con: Connection) = {
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    val storeHierLfdList = ListBuffer[Int]()
    try {
      pStmt = con.prepareStatement("SELECT distinct hier_lfd FROM zb_price_group_details where group_id= ?")
      pStmt.setInt(1, filterEnty.storeGroupId)
      rs = pStmt.executeQuery()
      while (rs.next()) {
        storeHierLfdList.+=(rs.getInt("hier_lfd"))
      }
    } catch {
      case sqlEx: SQLException => log.error("getGroupStoresFromGroupId  failed ", sqlEx)
      case ex: Exception       => log.error("getGroupStoresFromGroupId  failed ", ex)
    } finally {
      if (pStmt != null) pStmt.close
      if (rs != null) rs.close
    }
    storeHierLfdList
  }
  
  
  def getDateMap(con:Connection): HashMap[(Int,Int,Int,Int,Int),(java.util.Date,Int)] = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var dateTuple = new HashMap[(Int,Int,Int,Int,Int),(java.util.Date,Int)]()  
    try {    
      pstmt = con.prepareStatement("select ART_NR,ID,VAR,EK_GEBI_NR,VK_GEBI_NR,EKSG_XD_ID,LAGER_LIEF_NR  from zb_price ")
       rs = pstmt.executeQuery()
      while (rs.next()) {
        var artNr = rs.getInt("ART_NR")
        var varNr = rs.getInt("VAR")
        var ek_gebi_nr =rs.getInt("EK_GEBI_NR")
        var vk_gebi_nr =rs.getInt("VK_GEBI_NR")
        var id =rs.getInt("ID")
        var dcNr =rs.getInt("LAGER_LIEF_NR")
        var validTillDate=DateUtil.infiniteSqlDate  
        dateTuple += ( (artNr,varNr,ek_gebi_nr,vk_gebi_nr,dcNr)->( validTillDate,id))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getDateMap() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getDateMap() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    }
    dateTuple
  }// getMOQPercentage

  
  def getStoreDateMap(con:Connection): HashMap[(Int,Int),(java.util.Date)] = {
    var pstmt: PreparedStatement = null
    var rs: ResultSet = null
    var dateTuple = new HashMap[(Int,Int),(java.util.Date)]()  
    try {    
      pstmt = con.prepareStatement("select price_id,hier_lfd,VALID_TILL_DAT from zb_price_details")
       rs = pstmt.executeQuery()
      while (rs.next()) {   
        var id =rs.getInt("price_id")
        var sid =rs.getInt("hier_lfd")
        var validTillDate=if(rs.getDate("VALID_TILL_DAT")==null)DateUtil.infiniteSqlDate else   rs.getDate("VALID_TILL_DAT")      
        dateTuple += ( (id,sid)-> DateUtil.toUtilDate(validTillDate))
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getDateMap() SQL operation is failed ")
        throw sqlE
      }
      case e: Throwable => {
        log.error("getDateMap() operation is failed ")
        throw e
      }

    } finally {
      if (rs != null) rs.close()
      if (pstmt != null) pstmt.close()
    }
    dateTuple
  }// getMOQPercentage
  
  
  
  /*
   * checking the number validity
   */
  def checkIfNumber(str: String): Boolean = {
    try{
      Integer.parseInt(str)
    }catch{
      case ex: NumberFormatException => return false
      case _: NumberFormatException => return false
    }
   return true
  }

   /** Get the valid articles based on sg number for Flat Entities */
  def getArtBsdOnSGNoSearch4Flat(artList: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
    val artResult = ListBuffer[ArticleInfoEntity]()
    if (artList != null && artList.trim() != "") {
      val resultStr = artList.replaceAll("[\\.:|,| |;]", ",")
      if (resultStr.contains(",")) {
        val articles = resultStr.split(',')
        for (x <- articles) {
          if (checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.sgNr == x.toInt) {
              artResult.append(ele) // add to ListBuffer
            })
          }
        }
      } else {
        if (checkIfNumber(resultStr)) {
          artMD.foreach(ele => if (ele.sgNr == resultStr.toInt) {
            artResult.append(ele) // add to ListBuffer
          })
        }
      }
    }
    artResult
  }
  
  /** Get the valid articles based on sg number */
  def getArtBsdOnSGNoSearch(artList: String, artMD: ListBuffer[VKPMArticleEntity]): ListBuffer[VKPMArticleEntity] = {
    val artResult = ListBuffer[VKPMArticleEntity]()
    if (artList != null && artList.trim() != "") {
      val resultStr = artList.replaceAll("[\\.:|,| |;]", ",")
      if (resultStr.contains(",")) {
        val articles = resultStr.split(',')
        for (x <- articles) {
          if (checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.sgNo == x.toInt) {
              artResult.append(ele) // add to ListBuffer
            })
          }
        }
      } else {
        if (checkIfNumber(resultStr)) {
          artMD.foreach(ele => if (ele.sgNo == resultStr.toInt) {
            artResult.append(ele) // add to ListBuffer
          })
        }
      }
    }
    artResult
  }
  
/** Get the valid articles based on article number */
  def getArtBsdOnArtNoSearch(artList: String, artMD: ListBuffer[VKPMArticleEntity]): ListBuffer[VKPMArticleEntity] = {
    val artResult = ListBuffer[VKPMArticleEntity]()
     var artListStr=artList
    /** Apply article number filter, on master list */
    if (artListStr != null && artListStr.trim() != "") {
      artListStr= if (artListStr.contains(";")) artListStr.replaceAll(";", ",") else  artListStr
      
     artListStr= if (artListStr.contains(":")) artListStr.replaceAll(":", ",") else  artListStr
     
      artListStr= if (artListStr.contains(" ")) artListStr.replaceAll(" ", ",") else  artListStr
      
      if (artListStr.contains(",")) {
        val articles = artListStr.split(',')
        for (x <- articles) {
          if (checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.artNr == x.toInt) {
              artResult.append(ele)// add to ListBuffer
            })
          }
        }
      } else {
        if (checkIfNumber(artListStr)) {
          artMD.foreach(ele => if (ele.artNr == artListStr.toInt) {
            artResult.append(ele) // add to ListBuffer
          })
        }
      }

    }
    artResult
  }
  
  /** Get the valid articles based on article number for Flat Entities */
  
  def getArtBsdOnArtNoSearch4Flat(artList: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
    val artResult = ListBuffer[ArticleInfoEntity]()
    
    var artListStr=artList
    /** Apply article number filter, on master list */
    if (artListStr != null && artListStr.trim() != "") {
     artListStr= if (artListStr.contains(";")) artListStr.replaceAll(";", ",") else  artListStr
      
     artListStr= if (artListStr.contains(":")) artListStr.replaceAll(":", ",") else  artListStr
     
      artListStr= if (artListStr.contains(" ")) artListStr.replaceAll(" ", ",") else  artListStr
      
      if (artListStr.contains(",")) {
        val articles = artListStr.split(',')
        for (x <- articles) {
          if (checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.artno == x.toInt) {
              artResult.append(ele)// add to ListBuffer
            })
          }
        }
      } else {
        if (checkIfNumber(artListStr)) {
          artMD.foreach(ele => if (ele.artno == artListStr.toInt) {
            artResult.append(ele) // add to ListBuffer
          })
        }
      }

    }
    artResult
  }
  
  
  /** Get the valid articles based on article number for Flat Entities */
  
  def getArtBsdOnVarNoSearch4Flat(artList: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
    val artResult = ListBuffer[ArticleInfoEntity]()
    
    var artListStr=artList
    /** Apply article number filter, on master list */
    if (artListStr != null && artListStr.trim() != "") {
     artListStr= if (artListStr.contains(";")) artListStr.replaceAll(";", ",") else  artListStr
      
     artListStr= if (artListStr.contains(":")) artListStr.replaceAll(":", ",") else  artListStr
     
      artListStr= if (artListStr.contains(" ")) artListStr.replaceAll(" ", ",") else  artListStr
      
      if (artListStr.contains(",")) {
        val articles = artListStr.split(',')
        for (x <- articles) {
          if (checkIfNumber(x)) {
            artMD.foreach(ele => if (ele.varno == x.toInt) {
              artResult.append(ele)// add to ListBuffer
            })
          }
        }
      } else {
        if (checkIfNumber(artListStr)) {
          artMD.foreach(ele => if (ele.varno == artListStr.toInt) {
            artResult.append(ele) // add to ListBuffer
          })
        }
      }

    }
    artResult
  }

  

  /** Get the valid articles based on article description */
  def getArtBsdOnArtDescSearch4Flat(artDesc: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
    val artResult = ListBuffer[ArticleInfoEntity]()
    /** Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /** Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        val resDescCriteria = artDesc.replaceAll("%", "")
        artMD.foreach(ele => {
          if (ele.articleDescription.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
            artResult.append(ele) // add to the list
          }
        })
      } else if (artDesc.trim().startsWith("%")) {
        val resDescCriteria = artDesc.replaceAll("%", "")
        artMD.foreach(ele => if (ele.articleDescription.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } else if (artDesc.trim().endsWith("%")) {
        val resDescCriteria = artDesc.replaceAll("%", "")
        artMD.foreach(ele => if (ele.articleDescription.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } else {
        artMD.foreach(ele => if (ele.articleDescription.trim.equalsIgnoreCase(artDesc.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } // end of else 
    }
    artResult
  }// end of getArtBsdOnArtDescSearch

  /** Get the valid articles based on article description */
  def getArtBsdOnArtDescSearch(artDesc: String, artMD: ListBuffer[VKPMArticleEntity]): ListBuffer[VKPMArticleEntity] = {
    val artResult = ListBuffer[VKPMArticleEntity]()
    /** Apply article description filter, on master list */
    if (artDesc != null && artDesc.trim() != "") {
      /** Wild card search */
      if (artDesc.trim().startsWith("%") && artDesc.trim().endsWith("%")) {
        val resDescCriteria = artDesc.replaceAll("%", "")
        artMD.foreach(ele => {
          if (ele.artDesc.trim().toLowerCase.contains(resDescCriteria.trim().toLowerCase)) {
            artResult.append(ele) // add to the list
          }
        })
      } else if (artDesc.trim().startsWith("%")) {
        val resDescCriteria = artDesc.replaceAll("%", "")
        artMD.foreach(ele => if (ele.artDesc.trim().toLowerCase.endsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } else if (artDesc.trim().endsWith("%")) {
        val resDescCriteria = artDesc.replaceAll("%", "")
        artMD.foreach(ele => if (ele.artDesc.trim().toLowerCase.startsWith(resDescCriteria.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } else {
        artMD.foreach(ele => if (ele.artDesc.trim.equalsIgnoreCase(artDesc.trim().toLowerCase)) {
          artResult += (ele) // add to the list
        })
      } // end of else 
    }
    artResult
  }// end of getArtBsdOnArtDescSearch
	
	/* Get the valid articles based on MerchandiseGroup */ 
  def getArtBsdOnMerchandiseGroupSearch4Flat(merchGrp: String, artMD: ListBuffer[ArticleInfoEntity]): ListBuffer[ArticleInfoEntity] = {
        val artResult = ListBuffer[ArticleInfoEntity]()
   
    log.debug(" merchGrpId:" + merchGrp)
    /* Apply MerchandiseGroup filter, on master list */
    if (merchGrp != null && merchGrp.trim() != "") {

      if (merchGrp.trim().endsWith("/")) {
        artMD.foreach(ele => if (ele.merchandiseGroup.trim().toLowerCase.startsWith(merchGrp.trim().toLowerCase)) {
          artResult += (ele) // add to the map
        })

      } else {
        artMD.foreach(ele => if (ele.merchandiseGroup.trim.equalsIgnoreCase(merchGrp.trim().toLowerCase)) {
          artResult += (ele) // add to the map
        })
      }
    }
    artResult
  } //end of getArtBsdOnMerchandiseGroupSearch4Flat

  /* Get the valid articles based on MerchandiseGroup , search from MD */
  def getArtBsdOnMerchandiseGroupSearch(merchGrp: String, artMD: ListBuffer[VKPMArticleEntity]): ListBuffer[VKPMArticleEntity] = {
        val artResult = ListBuffer[VKPMArticleEntity]()

    log.debug(" merchGrp:" + merchGrp)
    /* Apply MerchandiseGroup filter, on master list */
    if (merchGrp != null && merchGrp.trim() != "") {

      if (merchGrp.trim().endsWith("/")) {
        artMD.foreach(ele => if (ele.merchGrp.trim().toLowerCase.startsWith(merchGrp.trim().toLowerCase)) {
          artResult += (ele) // add to the map
        })

      } else {
        artMD.foreach(ele => if (ele.merchGrp.trim.equalsIgnoreCase(merchGrp.trim().toLowerCase)) {
          artResult += (ele) // add to the map
        })
      }
    }
    artResult
  } //end of getArtBsdOnMerchandiseGroupSearch
	
  def getEksgId(): Int = {
    val con = RootApp.datasource.getConnection
    var pStmt: PreparedStatement = null
    var rs: java.sql.ResultSet = null
    var eksgId = 0
    try {
      pStmt = con.prepareStatement("select eksg_xd_id from zb_eksg_xd where eksg = ?")
      pStmt.setInt(1, filterEnty.puar)
      rs = pStmt.executeQuery()
      if (rs.next()) {
        eksgId = rs.getInt("eksg_xd_id")
      }
    } catch {
      case sqlE: SQLException => {
        log.error("getEksgId() operation is  failed:", sqlE)
      }
      case e: Exception => {
        log.error("getEksgId() operation is failed:", e)
      }
    } finally {
      if (pStmt != null) pStmt.close()
      if (rs != null) rs.close()
      if (con != null) con.close
    } //end of finally
    eksgId
  } //end of getEksgId

 

  
 
val subsysAndGebi = """
  SELECT subsys_art_nr, gebi
  FROM ma_subsys_zuord sub, ma_gebinde ma
WHERE 1 = 1
   AND wws_sl =
          (SELECT kz_wws
             FROM rt_vl2
            WHERE hier_lfd = ?                                 --?? --vl id
              AND TRUNC (SYSDATE) BETWEEN gueltig_ab AND gueltig_bis
              AND ROWNUM = 1)
   AND sub.art_nr  = ?
   AND var = ?
   AND sub.gebi_nr = ?                                           -- vk_gebi_nr
   AND ma.art_nr   = sub.art_nr
   AND ma.gebi_nr  = sub.gebi_nr
   AND ROWNUM      = 1
  """
                                                 
val getStorePrice =
    """ SELECT artId,
  storeid,
  hier_lfd,
  art_nr,
  var,
  gebi_nr,
  dc,
 zb300K01.GET_KOLLI_VK_PREIS4UFM(art_nr, var,gebi_nr,hier_lfd, trunc(sysdate), gebi_nr) today_nsp,
 zb300K01.GET_KOLLI_VK_PREIS4UFM(art_nr, var,gebi_nr,hier_lfd,trunc(sysdate+1), gebi_nr) curent_nsp,
  status,
  nsp
  
FROM
  ( 
SELECT DISTINCT 0 artId,
    0 storeid ,
    temp.hier_lfd,
    temp.art_nr,
    temp.var,
    temp.gebi_nr,
    temp.lief_nr dc,
    '' status,
    0 nsp
  FROM  zb_temp_artvargebi_supp temp 
  where 1=1
  and  not exists 
   
    (SELECT DISTINCT art_nr, var, vk_gebi_nr, lief_nr,hier_lfd
    FROM zb_price p,
      zb_price_details st
    WHERE 1      =1
    AND p.id     = st.price_id
    AND p.art_nr =temp.art_nr
    and p.var = temp.var
    and p.vk_gebi_nr = temp.gebi_nr
    and p.lager_lief_nr = temp.lief_nr
    and st.hier_lfd = temp.hier_lfd
    )
  UNION
  SELECT p.id artId,
    st.id storeid,
    st.hier_lfd,
    p.art_nr,
    p.var,
    p.vk_gebi_nr,
    p.lager_lief_nr dc,
    st.status,
    st.nsp
  FROM zb_price p,
    zb_price_details st,
    zb_temp_artvargebi_supp temp
  WHERE 1  =1
  AND p.id = st.price_id
  AND p.eksg_xd_id               = ?
  AND p.art_nr =temp.art_nr
  AND p.var    =temp.var
  AND p.vk_gebi_nr=temp.gebi_nr
  AND p.lager_lief_nr=temp.LIEF_NR
  AND st.hier_lfd = temp.hier_lfd
  )    """                                                
   
val getLogCost = """  SELECT DISTINCT md.art_nr,
  md.var,
  md.lief_nr,
  ABR_RICHT_KZ marksign,
  VERG_EINH valIndicator,
  LEIST_VERG_EUR logcost
FROM MA_HIER_VAR_LIEF_KOND_DAT md,
  (SELECT art_nr,
    var,
    gebi_nr,
    lief_nr
  FROM zb_temp_artvargebi_supp
  GROUP BY art_nr,
    var,
    gebi_nr,
    lief_nr
  ) temp
WHERE 1          =1
AND md.lief_nr   = temp.lief_nr
AND md.art_nr    = temp.art_nr
AND md.var       = temp.var
AND md.hier_lfd IN (?) --- better: pi_hier_lfd
AND TRUNC(sysdate) BETWEEN md.gueltig_ab AND md.gueltig_bis
AND md.kond_art = ?
 """

val insertDCRecordQry = """
  insert into zb_price (id, art_nr,var,ek_gebi_nr,lager_lief_nr,eksg_xd_id,erst_pers_nr,aend_pers_nr,erst_dat,letz_aend_dat,vk_gebi_nr) 
  values(?,?,?,?,?,?,?,?,sysdate,sysdate,?)
  """

  val insertStoreRecordQry = """
  insert into zb_price_details (id, price_id,hier_lfd,NSP,status,erst_pers_nr,aend_pers_nr,erst_dat,letz_aend_dat,VALID_TILL_DAT) 
  values(ZB_PRICE_DETAILS_ID_SEQ.NEXTVAL,?,?,?,?,?,?,sysdate,sysdate,?)
  """

  val checkDCRecordExist ="select id from zb_price where art_nr=? and var=? and ek_gebi_nr=? and vk_gebi_nr=? and eksg_xd_id=? and lager_lief_nr=?"
  
  
  val updateStorePriceQry = """
  update zb_price_details 
  set NSP = ?,status = ?, aend_pers_nr =?,letz_aend_dat = sysdate ,VALID_TILL_DAT=?
  where id=? and price_id = ? and hier_lfd = ? 
  """

  val getDCRecordIDQry = """SELECT ZB_PRICE_ID_SEQ.NEXTVAL FROM DUAL"""
  val getStoreRecordIDQry = """SELECT ZB_PRICE_DETAILS_ID_SEQ.NEXTVAL FROM DUAL"""
  
  /*
  * Query to get the PT
  */
  val ptQry = """
        select UC4_VERP_ART  as pt
       from  MA_GEBI_LOG_DAT
       where 1=1 
       and trunc( ?) between trunc( gueltig_ab) and trunc( gueltig_bis) 
       and art_nr = ?
       and gebi_nr = ?
    """
  
   /**
   * Missing article info from zb_artikel_view table
   */
  val artInfoQry = """
  SELECT distinct
              art.art_bez as artDesc 
             ,art.gebi content_bundle 
             ,art.sg_nummer  sgNr
               ,art.sorten_text || art.groessen_text as varDesc
            ,art.sorten_text sorttext
                  ,art.groessen_text sizetext
           FROM zb_artikel_view art, zb_projektartikel_xd pa
                 WHERE     1 = 1
            and art.art_nr  = ?
            and art.var     = ?
            and art.gebi_nr = ?
              AND pa.art_nr = art.art_nr
              AND pa.var = art.var
              AND pa.gebi_nr = art.gebi_nr
              and trunc(?) BETWEEN art.maj_gueltig_ab AND art.maj_gueltig_bis
                  and trunc(?) BETWEEN art.mam_gueltig_ab AND art.mam_gueltig_bis
                  and trunc(?) BETWEEN art.max_gueltig_ab AND art.max_gueltig_bis
            """

   val updateStatus ="""
   update zb_price_details  set status = ?, aend_pers_nr =?,letz_aend_dat = sysdate
  where 1=1
  and price_id in ( select id from  zb_price where art_nr=? and var=? and ek_gebi_nr=? and vk_gebi_nr=? and lager_lief_nr=?)
  and hier_lfd = ?
    """
    
    val nNekCurrDateQuery="""
  
      insert into zb_temp_artvargebi_xd ( art_nr ,var, gebi_nr,vk_gebi_nr, eksg_xd_id, projekt_xd_id, projektartikel_xd_id, bestell_typ, bestell_dat, lief_nr, nnek, stgrp_eur,with_stk )
SELECT a.art_nr, a.var, a.gebi_nr, zb300k01.get_vk_gebi_nr(a.art_nr,a.var,a.gebi_nr),eksg_xd_id, projekt_xd_id, projektartikel_xd_id, a.bestell_typ, a.bestell_dat, ma.lief_nr,
        zb150k01.get_zb_nnek(a.art_nr,a.var,gebi_nr,zb300k01.get_vk_gebi_nr(a.art_nr,a.var,a.gebi_nr),a.lief_nr,bestell_dat)/ stgrp_eur nnek, stgrp_eur,1
   FROM  ( SELECT DISTINCT zlb.art_nr,
                   zlb.var,
                   zlb.gebi_nr,
                   stoc.eksg_xd_id,
                   stoc.projekt_xd_id,
                   zlb.projektartikel_xd_id,
                   stoc.lief_nr,
                   stoc.bestell_typ,
                   stoc.bestell_dat
              FROM zb_bestellung stoc,
                   zb_lief_bestellung zlb
             WHERE 1 = 1
               AND stoc.tid = zlb.tid --- price link
               AND TRUNC(stoc.bestell_dat)=TRUNC(sysdate)
               AND TRUNC(stoc.liefer_dat) = TRUNC (sysdate)
               AND stoc.bestell_typ = 'STOC'
               AND zlb.artikel_status IN ('EXP','GRE')
               AND NVL (liefer_menge, bestell_menge) > 0
          UNION
            SELECT zbv.art_nr,
                   zbv.var,
                   zbv.gebi_nr,
                   stoc.eksg_xd_id,
                   stoc.projekt_xd_id,
                   zbv.projektartikel_xd_id,
                   stoc.lief_nr,
                   stoc.bestell_typ,
                   stoc.bestell_dat
             FROM zb_bestellung stoc,
                   zb_bestellung dist,
                   zb_bkz_verteilung zbv
             WHERE 1 = 1
               AND stoc.eksg_xd_id = dist.eksg_xd_id
               AND dist.tid        = zbv.tid
               AND stoc.tid        = zbv.tid_lief
               AND TRUNC(stoc.bestell_dat)=TRUNC(sysdate)
               AND TRUNC(dist.liefer_dat) = TRUNC (sysdate)
               AND NVL (wa_menge, akt_menge_1) > 0
               AND stoc.bestell_typ    = 'RUSU'
               AND zbv.status_export_mdls     = 'EXP'
         ) a, 
        ma_var_lief_dat ma
  WHERE 1 = 1
    AND ma.art_nr  = a.art_nr
    AND ma.var     = a.var
    AND MA.LIEF_NR = A.LIEF_NR
    AND TRUNC (a.bestell_dat) BETWEEN TRUNC (ma.gueltig_ab) AND TRUNC (ma.gueltig_bis)
    AND NOT EXISTS (SELECT 1 FROM zb_temp_artvargebi_xd bible
                   WHERE 1=1
                   AND bible.art_nr=a.art_nr
                   and bible.var=a.var
                   and bible.gebi_nr=a.gebi_nr
                    and bible.with_stk =1)
      """
  
  
    
    val inMemoryQuery="""   
      INSERT
INTO zb_temp_artvargebi_xd
  (
    art_nr ,
    var,
    gebi_nr,
    vk_gebi_nr,
    eksg_xd_id,
    projekt_xd_id,
    projektartikel_xd_id,
    bestell_typ,
    bestell_dat,
    lief_nr,
    nnek,
    stgrp_eur,
    with_stk
  )
SELECT DISTINCT art.art_nr,
  art.var,
  art.gebi_nr,
  zb300k01.get_vk_gebi_nr(art.art_nr,art.var,art.gebi_nr),
  art.eksg_xd_id,
  art.projekt_xd_id,
  art.projektartikel_xd_id,
  art.bestell_typ,
  TRUNC(sysdate),
  0,
  0,
  0,
  0
FROM
  (SELECT avg.art_nr,
    avg.var,
    avg.gebi_nr,
    proj.eksg_xd_id,
    proj.projekt_xd_id,
    p_art.projektartikel_xd_id,
    DECODE(proj.kz_sortiment_typ,2,'STOC','BBSU') bestell_typ
  FROM ZB_TEMP_ARTVARGEBI AVG,
    zb_projektartikel_xd p_art,
    zb_projekte_xd proj
  WHERE avg.art_nr      =p_art.art_nr
  AND avg.var           =p_art.var
  AND avg.gebi_nr       =p_art.gebi_nr
  AND proj.projekt_xd_id=p_art.projekt_xd_id
  AND proj.status       ='IWO'
  AND TRUNC(sysdate) BETWEEN proj.zeitr_von AND proj.zeitr_bis
  AND TRUNC(sysdate) BETWEEN p_art.gueltig_ab AND p_art.gueltig_bis
  ) art
WHERE 1=1
AND NOT EXISTS
  (SELECT 1
  FROM zb_temp_artvargebi_xd bible
  WHERE 1      =1
  AND bible.art_nr =art.art_nr
  AND bible.var    =art.var
  AND bible.gebi_nr=art.gebi_nr
  and bible.with_stk=1
  )   
      """

val priceNLogQry="""
  SELECT artId,
  storeid,
  hier_lfd,
  art_nr,
  var,
  gebi_nr,
  dc,
zb300K01.GET_KOLLI_VK_PREIS4UFM(art_nr, var,gebi_nr,hier_lfd, trunc(sysdate), gebi_nr) today_nsp,
zb300K01.GET_KOLLI_VK_PREIS4UFM(art_nr, var,gebi_nr,hier_lfd,trunc(sysdate+1), gebi_nr) curent_nsp,
  status,
  nsp,
  marksign,
  valIndicator,
  logcost
FROM
  ( 
SELECT DISTINCT 0 artId,
    0 storeid ,
    temp.hier_lfd,
    temp.art_nr,
    temp.var,
    temp.gebi_nr,
    temp.lief_nr dc,
    '' status,
    0 nsp,
    ABR_RICHT_KZ marksign,
    VERG_EINH valIndicator,
    LEIST_VERG_EUR logcost
  FROM  zb_temp_artvargebi_supp temp ,MA_HIER_VAR_LIEF_KOND_DAT md
  where 1=1
   AND md.lief_nr = temp.lief_nr         
  AND md.art_nr = temp.art_nr         
  AND md.var = temp.var       
  AND md.hier_lfd in (?) --- better: pi_hier_lfd            
  AND trunc(sysdate) between md.gueltig_ab and md.gueltig_bis
  AND   md.kond_art  = 12
  and  not exists 
   
    (SELECT DISTINCT p.art_nr,p.var,p.vk_gebi_nr, temp.lief_nr,temp.hier_lfd
   FROM zb_price p,
      zb_price_details st
    WHERE 1      =1
    AND p.id     = st.price_id
    AND p.art_nr =temp.art_nr
    and p.var = temp.var
    and p.vk_gebi_nr = temp.gebi_nr
    and p.lager_lief_nr = temp.lief_nr
    and st.hier_lfd = temp.hier_lfd
    )
  UNION
  SELECT p.id artId,
    st.id storeid,
    st.hier_lfd,
    p.art_nr,
    p.var,
    p.vk_gebi_nr,
    p.lager_lief_nr dc,
    st.status,
    st.nsp,
    ABR_RICHT_KZ marksign,
    VERG_EINH valIndicator,
    LEIST_VERG_EUR logcost
  FROM zb_price p,
    zb_price_details st,
    zb_temp_artvargebi_supp temp,
    MA_HIER_VAR_LIEF_KOND_DAT md
  WHERE 1  =1
  AND p.id = st.price_id
  AND p.eksg_xd_id               = ?
  AND p.art_nr =temp.art_nr
  AND p.var    =temp.var
  AND p.vk_gebi_nr=temp.gebi_nr
  AND p.lager_lief_nr=temp.LIEF_NR
  AND st.hier_lfd = temp.hier_lfd
  AND md.lief_nr = temp.lief_nr         
  AND md.art_nr = temp.art_nr         
  AND md.var = temp.var       
  AND md.hier_lfd in (?) --- better: pi_hier_lfd            
  AND trunc(sysdate) between md.gueltig_ab and md.gueltig_bis
  AND   md.kond_art  = 12
  )  
"""

val getLogCostCountryLevelCheck = """   SELECT n_value FROM c02_parameters WHERE NAME = 'PI_WWS'  """

}

