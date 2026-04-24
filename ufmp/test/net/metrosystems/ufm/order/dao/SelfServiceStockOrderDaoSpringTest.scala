package net.metrosystems.ufm.order.dao

import org.junit.Assert._
import org.junit.runner.RunWith
import org.scalatest.junit.JUnitSuite
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.stereotype.Repository
import org.springframework.test.annotation.Rollback
import org.springframework.test.context.ContextConfiguration
import org.springframework.transaction.annotation.Transactional
import org.springframework.test.context.junit4.SpringJUnit4ClassRunner
import net.metrosystems.ufm.generalparameter.dao.DCSupplierDAOImpl
import net.metrosystems.ufm.generalparameter.domain.DCSupplier
import org.springframework.transaction.annotation.Propagation
import org.mockito.internal.util.MockitoSpy
import org.scalatest.mock.MockitoSugar
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import org.junit.Ignore
import org.junit.Test
@ContextConfiguration(Array("classpath:test-context.xml"))
@RunWith(classOf[SpringJUnit4ClassRunner])
class SelfServiceStockOrderDaoSpringTest extends JUnitSuite with MockitoSugar{
  @Autowired
  var selfServiceStockOrderDao: SelfServiceStockOrderDaoImpl = _
  @Test
  @Ignore
  def getSelfServiceStockOrders {
    var selfServiceStockOrderCriteria:SelfServiceStockOrderFilter=SelfServiceStockOrderFilter()
    val listOfOrders=selfServiceStockOrderDao.getSelfServiceStockOrders(selfServiceStockOrderCriteria)
  }


}