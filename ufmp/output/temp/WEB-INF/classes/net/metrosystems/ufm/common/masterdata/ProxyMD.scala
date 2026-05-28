package net.metrosystems.ufm.common.masterdata

import java.util.Date
import scala.annotation.serializable
import scala.collection.immutable.HashMap
import net.metrosystems.base.web.RootApp
import net.metrosystems.ufm.common.calc.ArtVarGeb
import java.sql.Connection

import scala.concurrent._
import ExecutionContext.Implicits.global
import java.util.concurrent.TimeUnit

object ProxyMD {

  var IMDRefreshInterval = 10
  //over lap of 2 minutes considered to refresh query
  var IMDRefreshIntervalOverlap = IMDRefreshInterval + 2
  var isRefresh = true

}

@serializable
class ProxyMD {
  private var storeInfoGlue: StoreInfoGlue = new StoreInfoGlue()

  private var artInfoGlue: ArticleInfoGlue = new ArticleInfoGlue()

  private var dcInfoGlue: DCInfoGlue = new DCInfoGlue()

  private var artDCStoreInfoGlue: ArtDCStoreInfoGlue = new ArtDCStoreInfoGlue()
  val refresh = future {
    if (!RootApp.isLocal) {
      //wait for the refresh interval
      TimeUnit.MINUTES.sleep(ProxyMD.IMDRefreshIntervalOverlap)
      //start the refresh threads
      doArticleRefresh()
      doStoreRefresh()
      doArtDCStRelRefresh()
    }
  }

  //  var refDate = RootApp.dateFormat.parse("12.12.2011")

  //  lazy val ArtDCStoreInfo = {
  //    try {
  //        artDCStoreInfoGlue.getArtDCStoreInfoMap() //Load the Article DC Store relation with EK_GEBI
  //    } catch {
  //      case _ => List[ArtDCStoreTreeEntity]()
  //    }
  //  }

  //  lazy val artStoreTree = ArtDCStoreInfo.groupBy(_.avg).mapValues(_.map(_.hierLfd)).toList
  //  lazy val artDCStoreTree = ArtDCStoreInfo.groupBy(_.avg).mapValues(s => s.groupBy(_.dcId).mapValues(_.map(_.hierLfd)))  

  def getArticleInfoMap(validityDate: Date = new Date(),
    artVG: ArtVarGeb = null, con:Connection = null, isRefreshReq: Boolean = true): HashMap[ArtVarGeb, ArticleInfoEntity] = {

    artInfoGlue.getArticleInfoMap(validityDate, artVG, con,isRefreshReq)
  }

  def getArticleInfoListMap(validFrom: Date,
    validTo: Date, artVG: ArtVarGeb = null): HashMap[ArtVarGeb, List[ArticleInfoEntity]] = {

    artInfoGlue.getArticleInfoListMap(validFrom, validTo, artVG)
  }

  def getDCInfoMap(): HashMap[Int, DCInfoEntity] = {

    dcInfoGlue.getDCInfoMap()
  }

  def getStoreInfoMap(validityDate: Date = new Date(),
    hierLfd: Int = 0): HashMap[Int, StoreInfoEntity] = {

    storeInfoGlue.getStoreInfoMap()
  }

  def getArtDCStoreInfoMap(validityDate: Date = new Date(),
    artVG: ArtVarGeb = null,isRefreshReq:Boolean =true): List[ArtDCStoreTreeEntity] = {
    artDCStoreInfoGlue.getArtDCStoreInfoMap(validityDate, artVG,isRefreshReq)
  }
  
  def getArtDCStoreInfoMap_allStores(validDate: Date = new Date(), artVG: ArtVarGeb = null): List[ArtDCStoreTreeEntity] = {
    artDCStoreInfoGlue.getArtDCStoreInfoMap_allStores(validDate, artVG)
  }

  /*
   * Article refresh actor will alive until the isRefresh is true
   */
  def doArticleRefresh() = future {
    while (ProxyMD.isRefresh) {
      storeInfoGlue.doReload()
      Wait()
    }
  }
  /*
   * Store refresh actor will alive until the isRefresh is true
   */
  def doStoreRefresh() = future {
    while (ProxyMD.isRefresh) {
      artInfoGlue.doRefresh()
      Wait()
    }
  }
  /*
   * Article DC Store Relation refresh actor will alive until the isRefresh is true
   */
  def doArtDCStRelRefresh() = future {
    while (ProxyMD.isRefresh) {
      artDCStoreInfoGlue.doRefresh()
      Wait()
    }
  }

  /*
   * Article DC Store Relation refresh actor will alive until the isRefresh is true
   */
  def doReloadAll() {
    Wait()
    //For store reload and refresh are same
    artDCStoreInfoGlue.doReload()
    artInfoGlue.doReload()
  }

  //wait method for refresh interval
  def Wait() {
    TimeUnit.MINUTES.sleep(ProxyMD.IMDRefreshInterval)
  }

}