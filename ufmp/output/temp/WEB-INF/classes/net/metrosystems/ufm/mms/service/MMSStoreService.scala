package net.metrosystems.ufm.mms.service

import net.metrosystems.ufm.mms.domain.MMSStore
import org.springframework.stereotype.Service
import org.springframework.transaction.annotation.Transactional
import net.metrosystems.ufm.mms.dao.MMSStoreDAO
import org.springframework.beans.factory.annotation.Autowired

trait MMSStoreService {
  def findStoreById(storeId: Long): Option[MMSStore]
  def getStoreStocksForArticle(artNr: Int, varNr: Int, gebiNr: Int):  Map[Float, Float]

}
@Service
class MMSStoreServiceImpl extends MMSStoreService {
  @Autowired
  var mmsStoreDao:MMSStoreDAO=_
  
  
  
  @Transactional(readOnly = true)
  def findStoreById(storeId: Long): Option[MMSStore]={
    mmsStoreDao.findStoreById(storeId)
  }
  
  @Transactional(readOnly=true)
  def getStoreStocksForArticle(artNr: Int, varNr: Int, gebiNr: Int):   Map[Float, Float]=mmsStoreDao.getStoreStocksForArticle(artNr, varNr, gebiNr);
  

}