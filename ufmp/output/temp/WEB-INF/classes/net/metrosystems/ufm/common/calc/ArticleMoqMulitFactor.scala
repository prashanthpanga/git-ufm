package net.metrosystems.ufm.common.calc

import scala.annotation.serializable
import scala.collection.mutable.HashMap

import net.metrosystems.ufm.common.masterdata.ArticleInfoGlue

object ArticleMoqMulitFactor {
  /* 
   * on startup all values are read once, late on that Method can be called to reload Data
   */
  def init() {
    // find all articles for all days for UFM 
    val allArt = new ArticleInfoGlue().loadAll()
    // find all DC related Stuff

    // find all Supp related Stuff 
    //PENDING  
  }

  val artSupp = new HashMap[ArtVarGeb, List[SuppQuantityInfo]]()
  val artDC = new HashMap[ArtVarGeb, List[DCQuantityInfo]]()

  def addSuppMoqMultiFactor(artNo: Int, varNo: Int, gebNo: Int, suppID: Int, delDate: String, moq: Short, multifact: Boolean) {
    val artVarGeb = ArtVarGeb(artNo: Int, varNo: Int, gebNo: Int)
    val list = artSupp.get(artVarGeb).getOrElse(List[SuppQuantityInfo]())
    val suppQuant = list.find(_.suppID == suppID).getOrElse({
      val sq = new SuppQuantityInfo(suppID);
      list.+:(sq);
      sq
    })

    suppQuant.addDeliveryDayQuntityInfo(delDate, moq, multifact)
  }

  def addDCMoqMultiFactor(artNo: Int, varNo: Int, gebNo: Int, dcID: Int, delDate: String, moq: Short, multifact: Boolean) {
    val artVarGeb = ArtVarGeb(artNo: Int, varNo: Int, gebNo: Int)
    val list = artDC.get(artVarGeb).getOrElse(List[DCQuantityInfo]())

    val dcQuant = list.find(_.dcID == dcID).getOrElse({
      val sq = new DCQuantityInfo(dcID);
      list.+:(sq);
      sq
    })
    dcQuant.addDeliveryDayQuntityInfo(delDate, moq, multifact)
  }

  def findSuppMoqMulti(artNo: Int, varNo: Int, gebNo: Int, suppID: Int, delDate: String) = {
    val artVarGeb = ArtVarGeb(artNo: Int, varNo: Int, gebNo: Int)
    val supQuantInfo = artSupp.get(artVarGeb).get.find(_.suppID == suppID).get
    supQuantInfo.find(delDate)
  }

  def findDCMoqMulti(artNo: Int, varNo: Int, gebNo: Int, dcID: Int, delDate: String) = {
    val artVarGeb = ArtVarGeb(artNo: Int, varNo: Int, gebNo: Int)
    val dcQuantInfo = artDC.get(artVarGeb).get.find(_.dcID == dcID).get
    dcQuantInfo.find(delDate)
  }
  
  init()
}
