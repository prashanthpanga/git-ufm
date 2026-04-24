package net.metrosystems.base.persistence
import java.sql.DriverManager;

object DBConnector {
  Class.forName("org.h2.Driver")
  implicit val ds = () => DriverManager.getConnection("jdbc:h2:tcp://localhost/~/abc", "abc", "kdBias01ppadM" )
  
}