package net.metrosystems.ufm.generalparameter.service

import scala.collection.mutable.ListBuffer
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import org.springframework.stereotype.Service
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.transaction.annotation.Transactional
import net.metrosystems.ufm.generalparameter.dao.DCSupplierDAOImpl
import org.springframework.stereotype.Repository
import net.metrosystems.ufm.generalparameter.dao.DCSupplierDAO
import net.metrosystems.base.util.StateChangeType
import net.metrosystems.ufm.order.dao.OrderDAO

/**
 * This class is used to delegate to the DB layer
 *
 *
 * the persistence operations for the DCSupplier screen
 */

trait DCSupplierService {
  /**
   * Persist operations to the database (either update or insert)
   * @param suppliers - the list of suppliers to save
   * @param userId - the id of the user
   */
  def doSync(suppliers: List[DCSupplier], userId: String)

  /**
   * Load all DC suppliers from DB
   * @return - the list of suppliers
   */
  def doLoadAll(): List[DCSupplier]
  /**
   * Check if a DCSupplier can be deleted
   * @param entity - the DC supplier to check
   */
  def isDCSupplierNotUsed(entity: DCSupplier): Boolean

  /**
   * Verify if a given supplierNumber is already used in the DCSuppliers table (ZB_LAEGER)
   * @param supplierNumber
   * @return <code>true</code> if the supplier is used or <code>false</code> otherwise
   */
  def isSupplierReferredByExistingDC(supplierNumber: Long): Boolean

  /**
   * Get the name of a given supplier by supplierNumber
   * @param supplierNumber
   * @return - the <code>Option(Name)</code> if the supplier exists and it's valid
   */
  def getSupplierName(supplierNumber: Long): Option[String]

}
@Service
class DCSupplierServiceImpl extends DCSupplierService {
  @Autowired
  var dcSupplierDao: DCSupplierDAO = _
  @Autowired
  var orderDao: OrderDAO = _

  @Transactional
  def doSync(suppliers: List[DCSupplier], userId: String) = {
    val dcListToSave = suppliers.filter(_.changeType == StateChangeType.ADD).toList
     val dcListToUpdate = suppliers.filter(_.changeType == StateChangeType.UPDATE).toList
    val dcListToDelete = suppliers.filter(_.changeType == StateChangeType.DELETE).toList

    if ((!dcListToSave.isEmpty) || (!dcListToUpdate.isEmpty) || (!dcListToDelete.isEmpty)) {

      if (!dcListToSave.isEmpty)
        dcSupplierDao.insertList(dcListToSave, userId)
      if (!dcListToUpdate.isEmpty)
        dcSupplierDao.updateList(dcListToUpdate, userId)
      if (!dcListToDelete.isEmpty) {
        //verify that DCSuppliers are not in use in order table-TODO optimize this
        val dcSuppliersInUseList = dcListToDelete.filterNot(dcSupplier => orderDao.isDCSupplierNotUsed(dcSupplier))
        if (dcSuppliersInUseList.isEmpty) {
          dcSupplierDao.deleteList(dcListToDelete)
        } else {
          val supplierNumbers=dcSuppliersInUseList.map(dcSupplier => dcSupplier.supplierNumber)
          throw new DCSupplierInUseException("Unable to delete. The DC supplier(s) " + supplierNumbers + " is/are in use.")
        }
      }
    }

  }

  /**
   * Load all DC suppliers from DB
   * @return - the list of suppliers
   */
  @Transactional(readOnly = true)
  def doLoadAll(): List[DCSupplier] = dcSupplierDao.loadAll

  /**
   * Check if a DCSupplier can be deleted
   * @param entity - the DC supplier to check
   */
  @Transactional(readOnly = true)
  def isDCSupplierNotUsed(entity: DCSupplier) = orderDao.isDCSupplierNotUsed(entity)

  /**
   * Verify if a given supplierNumber is already used in the DCSuppliers table (ZB_LAEGER)
   * @param supplierNumber
   * @return <code>true</code> if the supplier is used or <code>false</code> otherwise
   */
  @Transactional(readOnly = true)
  def isSupplierReferredByExistingDC(supplierNumber: Long): Boolean = dcSupplierDao.isSupplierReferredByExistingDC(supplierNumber)

  /**
   * Get the name of a given supplier by supplierNumber
   * @param supplierNumber
   * @return - the <code>Option(Name)</code> if the supplier exists and it's valid
   */
  @Transactional(readOnly = true)
  def getSupplierName(supplierNumber: Long) = {
    dcSupplierDao.getSupplierName(supplierNumber)
  }
}

/**
 * Exception thrown to prevent a DC from being deleted if still in use
 * @param message
 */
class DCSupplierInUseException(message: String) extends Exception {

}