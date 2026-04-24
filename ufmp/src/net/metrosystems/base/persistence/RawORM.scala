package net.metrosystems.base.persistence
import java.sql.{ DriverManager, ResultSet, PreparedStatement, Connection }

class RawORM {
  def execute(ds: () => Connection, sql: String) {
    execute(ds, sql, Nil)
  }

  //Use List[Any] instead of List[Object] so that elements can be primitives
  def execute(ds: () => Connection, sql: String, params: List[Any]) {
    execute(ds, true, sql, params, (st: PreparedStatement) => st.executeUpdate)
  }
  
   def executeAndStayOpen(ds: () => Connection, sql: String, params: List[Any]) {
    execute(ds, false, sql, params, (st: PreparedStatement) => st.executeUpdate)
  }

  def execute(ds: () => Connection, canClose: Boolean, sql: String, params: List[Any], executor: PreparedStatement => Unit) {
    val con = ds()
    try {
      var st = con.prepareStatement(sql)
      try {
        //zip (a, b, c) with (0, 1, 2) to get ((a, 0), (b, 1), (c, 2))
        params.zipWithIndex.foreach {
          //case p1 => e1 can be seen as an anonymous function: x => x matches { case p1 => e1 }
          case (value: java.sql.Timestamp, idx) => st.setTimestamp(idx + 1, value)
          case (value: java.sql.Date, idx) => st.setDate(idx + 1, value)

          case (value: java.util.Date, idx) => {
            val sqlDate= if (value== null) null else new java.sql.Date(value.getTime())  ;
            st.setDate(idx + 1, sqlDate)
          }
          case (value: Double, idx) => st.setDouble(idx + 1, value)
          case (value: java.math.BigDecimal, idx) => st.setBigDecimal(idx + 1, value)
          case (value: Int, idx) => st.setInt(idx + 1, value)
          case (value: Float, idx) => st.setFloat(idx + 1, value)
          case (value: String, idx) => st.setString(idx + 1, value)
          case (value, idx) => st.setObject(idx + 1, value)

        }
        executor(st)
      } finally {
        st.close
      }
    } finally {    	
      if(canClose) con.close
    }
  }

  def load[A](ds: () => Connection, sql: String, params: List[Any], objMapper: ResultSet => A): List[A] = {
    var result = List[A]()
    execute(ds, true, sql, params, (st: PreparedStatement) => {
      val rs = st.executeQuery
      try {
        while (rs.next) {
          result = objMapper(rs) :: result
        }
      } finally {
        rs.close
      }
    })
    result.reverse
  }
  
  def loadUntyped(ds: () => Connection, sql: String, params: List[Any], objMapper: ResultSet => Any): List[Any] = {
    var result = List[Any]()
    execute(ds, true, sql, params, (st: PreparedStatement) => {
      val rs = st.executeQuery
      try {
        while (rs.next) {
          result = objMapper(rs) :: result
        }
      } finally {
        rs.close
      }
    })
    result.reverse
  }
  
  /**
   * To execute the given sql to load the values with given connection object.
   * If canClose param is true - the connection will be closed, else the connection will not be closed
   * This will help in maintaining the operations in a single transaction.
   */
  def loadWithCon[A](ds: () => Connection, canClose: Boolean, sql: String, params: List[Any], objMapper: ResultSet => A): List[A] = {
    var result = List[A]()
    execute(ds, canClose, sql, params, (st: PreparedStatement) => {
      val rs = st.executeQuery
      try {
        while (rs.next) {
          result = objMapper(rs) :: result
        }
      } finally {
        rs.close
      }
    })
    result.reverse
  }
}

/**
    Class.forName("org.h2.Driver")
    val t = new JdbcTemplate
    val ds = () => DriverManager.getConnection("jdbc:h2:~/test")
    t.execute(ds, "drop table products if exists")
    t.execute(ds, "create table products (id long primary key, name varchar(128))")
    val insertSql = "insert into products values(?, ?)"
    t.execute(ds, insertSql, List(100, "p1")) //the list is the parameters
    t.execute(ds, insertSql, List(101, "p2")) //ditto
    val ps = t.load[Product](ds, "select * from products", Nil,
      { //this function maps a record into an object
        (rs) => new Product(rs.getLong("id"), rs.getString("name"))
      })

  }
 */

