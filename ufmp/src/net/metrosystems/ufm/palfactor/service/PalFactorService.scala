package net.metrosystems.ufm.palfactor.service

import org.springframework.beans.factory.annotation.Autowired
import org.springframework.stereotype.Service
import org.springframework.transaction.annotation.Transactional
import net.metrosystems.ufm.palfactor.dao.PalFactorDAO
import net.metrosystems.ufm.palfactor.entity.PalFactorEntity
import net.metrosystems.ufm.palfactor.entity.PalFactorSelFilterEntity
import scala.collection.mutable.ListBuffer
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.common.calc.ArtVarGeb

trait PalFactorService {
  def doLoadAll(filterEntity: PalFactorSelFilterEntity): List[PalFactorEntity]
  def doSync(rows: ListBuffer[PalFactorEntity], userId: String)
  def getPalFactor(avg: ArtVarGeb, supNo: String): String
}

@Service
class PalFactorServiceImpl extends PalFactorService {
  @Autowired
  var palFactorDao: PalFactorDAO = _

  @Transactional(readOnly = true)
  def doLoadAll(filterEntity: PalFactorSelFilterEntity): List[PalFactorEntity] = palFactorDao.loadAll(filterEntity)

  @Transactional(readOnly = true)
  def doSync(rows: ListBuffer[PalFactorEntity], userId: String) = {
    palFactorDao.updateRows(rows.filter(_.changeType == StateChangeType.UPDATE), userId)
    palFactorDao.addRows(rows.filter(_.changeType == StateChangeType.ADD), userId)
    palFactorDao.deleteRows(rows.filter(_.changeType == StateChangeType.DELETE))
  }

  @Transactional(readOnly = true)
  def getPalFactor(avg: ArtVarGeb, supNo: String): String = palFactorDao.getPalFactor(avg, supNo)

}
