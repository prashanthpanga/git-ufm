package net.metrosystems.ro.transition.generalparameter.comp

import org.junit.Test
import org.junit.Assert._
import org.scalatest.junit.JUnitSuite
import net.metrosystems.ufm.generalparameter.service.DCSupplierInUseException
import net.metrosystems.ufm.generalparameter.entity.{ DCSupplierTabGlue }
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import org.scalatest.mock.MockitoSugar
import org.mockito.Mockito._
import org.junit.Before
import net.metrosystems.ufm.generalparameter.service.DCSupplierService
import net.metrosystems.ufm.generalparameter.service.DCSupplierService
import net.metrosystems.ufm.generalparameter.dao.DCSupplierDAOImpl
import net.metrosystems.ufm.generalparameter.service.DCSupplierServiceImpl
import net.metrosystems.ufm.order.dao.OrderDAO
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChange
import net.metrosystems.base.util.StateChangeType

/**
 * Unit test using mock for the service class
 */
class DCSupplierServiceTest extends JUnitSuite with MockitoSugar {

  var dcGlueMock: DCSupplierDAOImpl = _
  var orderDaoMock: OrderDAO = _
  var dcSupplierService: DCSupplierServiceImpl = new DCSupplierServiceImpl

  @Before
  def setup = {
    dcGlueMock = mock[DCSupplierDAOImpl]
    orderDaoMock = mock[OrderDAO]
  }

  @Test
  def testLoadAllMock() {
    dcSupplierService.dcSupplierDao = dcGlueMock
    dcSupplierService.orderDao = orderDaoMock
    when(dcGlueMock.loadAll) thenReturn (List())
    val suppliersList = dcSupplierService.doLoadAll
    verify(dcGlueMock).loadAll()
  }

  @Test(expected = classOf[DCSupplierInUseException])  
  def doSyncDeleteSuppliersInUse() {
    dcSupplierService.dcSupplierDao = dcGlueMock
    dcSupplierService.orderDao = orderDaoMock
    val dcSupplier1 = DCSupplier(Option(10), Option("ZB_LAGER_TEST"), Option(20001l), Option(10),true,false, false,false,false)
    val dcSupplier2 = DCSupplier(Option(10), Option("ZB_LAGER_TEST"), Option(20001l), Option(10),true,false,false,false,false)

    dcSupplier1.setChangeType(StateChangeType.DELETE)
    dcSupplier2.setChangeType(StateChangeType.DELETE)
    when(dcSupplierService.isDCSupplierNotUsed(dcSupplier1)).thenReturn(false)
    when(dcSupplierService.isDCSupplierNotUsed(dcSupplier2)).thenReturn(false)
    dcSupplierService.doSync(List(dcSupplier1, dcSupplier2), "TEST")

  }
    @Test  
  def doSyncDeleteClear() {
    dcSupplierService.dcSupplierDao = dcGlueMock
    dcSupplierService.orderDao = orderDaoMock
    val dcSupplier1 = DCSupplier(Option(10), Option("ZB_LAGER_TEST"), Option(20001l), Option(10), true,false,false,false,false)
    val dcSupplier2 = DCSupplier(Option(10), Option("ZB_LAGER_TEST"), Option(20001l), Option(10), true,false,false,false,false)

    dcSupplier1.setChangeType(StateChangeType.DELETE)
    dcSupplier2.setChangeType(StateChangeType.DELETE)
    when(dcSupplierService.isDCSupplierNotUsed(dcSupplier1)).thenReturn(true)
    when(dcSupplierService.isDCSupplierNotUsed(dcSupplier2)).thenReturn(true)
    dcSupplierService.doSync(List(dcSupplier1, dcSupplier2), "TEST")

  }

}