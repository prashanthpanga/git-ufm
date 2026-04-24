package net.metrosystems.ufm.order.dao

import org.junit.Test
import org.junit.runner.RunWith
import org.scalatest.Ignore
import org.scalatest.junit.JUnitSuite
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.test.context.ContextConfiguration
import org.springframework.test.context.junit4.SpringJUnit4ClassRunner
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderFilter
import net.metrosystems.ufm.order.selfservicestock.domain.SelfServiceStockOrderArticleEntity

@ContextConfiguration(Array("classpath:test-context.xml"))
@RunWith(classOf[SpringJUnit4ClassRunner])
class OrderDAOImplTest extends JUnitSuite {
  @Autowired
  var orderDAO:OrderDAO=_
  
  @Test
  @Ignore
  def getSelfServiceOrders{
    val selfServiceStockCriteria =SelfServiceStockOrderFilter()
    val selfServiceOrdersList:List[SelfServiceStockOrderArticleEntity]=orderDAO.loadSelfServiceOrders(selfServiceStockCriteria,"")
    //assertFalse(selfServiceOrdersList.isEmpty)
  }

}