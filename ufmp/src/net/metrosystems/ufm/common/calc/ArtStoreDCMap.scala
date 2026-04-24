package net.metrosystems.ufm.common.calc
import scala.collection.mutable.HashMap

class ArtDCStoreMap {

  // ATTENTION first parameter is  ID, second is STORE  ID
  val article = HashMap[ArtVarGeb, HashMap[Int, Int]]()

  def addRecord(artNo: Int, varNo: Int, gebNo: Int, storeID: Int, dcID: Int) {
    val dcStoresForArt = article.get(new ArtVarGeb(artNo, varNo, gebNo)).getOrElse(HashMap[Int, Int]())
    dcStoresForArt.put( dcID, storeID)
  }

  def findDCs(artNo: Int, varNo: Int, gebNo: Int ) = {
    val dcStore = article.get(new ArtVarGeb(artNo, varNo, gebNo)).getOrElse(HashMap((0, 0)))
//    dcStore.keySet.companionxxx
  }
   def findDCforStores(artNo: Int, varNo: Int, gebNo: Int, storeIDs: List[Int] ) = {
    val dcStore = article.get(new ArtVarGeb(artNo, varNo, gebNo)).getOrElse(HashMap((0, 0)))
    val listOfResult = for(id<- storeIDs ) yield dcStore.get(id)
  }
  
  def findStores(artNo: Int, varNo: Int, gebNo: Int, dcID: Int) = {
    val dcStore = article.get(new ArtVarGeb(artNo, varNo, gebNo)).getOrElse(HashMap((dcID, 0)))
    dcStore.get(dcID)
  }
  
  def findStoreDCList(artNo: Int, varNo: Int, gebNo: Int ) = {
    article.get(new ArtVarGeb(artNo, varNo, gebNo)).getOrElse(HashMap[Int, Int]((0, 0)))
  }
  
  
}