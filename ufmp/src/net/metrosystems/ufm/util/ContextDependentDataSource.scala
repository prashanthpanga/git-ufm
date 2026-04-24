package net.metrosystems.ufm.util

import javax.naming.InitialContext
import javax.naming.Context
import org.springframework.context.annotation.Configuration
import org.springframework.context.annotation.Bean

@Configuration
class ContextDependentDataSource {

  @Bean(name = Array("dataSource"))
  def initDatasource = {
    val ctx = new InitialContext();
    var ctxDS: javax.sql.DataSource = null
    try {
      //oc4j data source connection  
      ctxDS = ctx.lookup("jboss/datasources/UFMOD_DS").asInstanceOf[javax.sql.DataSource]
    } catch {

      //apache data source connection
      case _: Throwable => try {
        val envContext = ctx.lookup("java:/comp/env").asInstanceOf[Context]
        ctxDS = envContext.lookup("jdbc/UCP_UFM").asInstanceOf[javax.sql.DataSource]

      } catch {
        case e: Exception => println("Error Creating data source : " ,e)
        case _: Throwable => println("Unkonwn Error on datasource creation")
      }
    }
    ctxDS
  }

}