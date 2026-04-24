package net.metrosystems.ufm.totalOrderAmount.glue

import java.math.BigDecimal
import java.sql.ResultSet

import scala.annotation.serializable

import net.metrosystems.base.persistence.{DBGlue, Persistable}



@serializable
class TotalOrderAmountMainGlue extends DBGlue[ToaEntry]{
  implicit def intToBigDec(i:Int) = new java.math.BigDecimal(i) 
  
  /** 
   * Use the Option to ensure that it will stil work if null values are there - that happens if night run fails ...  
   */
  def defaultMapping = (rs: ResultSet) => new ToaEntry( (Option(rs.getInt("lief_nr")).getOrElse( 0) ),
      													(Option( rs.getInt("lager_nr")).getOrElse( 0) ),
      													(Option( rs.getBigDecimal("amount")).getOrElse( new BigDecimal(0))) ,
      													(Option(rs.getString("name")).getOrElse( "" )),
      													(Option( rs.getBigDecimal("KG")).getOrElse( new BigDecimal(0))),
      													(Option( rs.getInt("STK")).getOrElse( 0) ))

  def loadAll() = _load("",Nil)
  
  def load(id: Int) = _load("", List(id)).head
  
  def loadAllT(eksg: String, orderDay: java.util.Date, deliveryDayFrom: java.util.Date, deliveryDayUntil: java.util.Date) ={
  val ( sql, list) = if( orderDay!= null  ){ ("""
SELECT 
    LIEF_NR, NAME, LAGER_NR, AMOUNT, KG, STK
FROM 
    zb_total_order_amount_view
WHERE
    EKSG = ?
    AND BESTELL_DAT = ?
    AND LIEFER_DAT between ? AND ?""",List(eksg, orderDay, deliveryDayFrom, deliveryDayUntil))
    } else{("""
SELECT 
    LIEF_NR, NAME, LAGER_NR, AMOUNT, KG, STK
FROM 
    zb_total_order_amount_view
WHERE
    EKSG = ?
    AND LIEFER_DAT between ? AND ?""",List(eksg, deliveryDayFrom, deliveryDayUntil)) 
  }
      _load(sql,list )
  }

  def loadAllOneDay(eksg: String, orderDay: java.util.Date, deliveryDayFrom: java.util.Date) = {
     val ( sql, list) = if( orderDay!= null  ){ ("""
SELECT 
    LIEF_NR, NAME, LAGER_NR, AMOUNT, KG, STK
FROM 
    zb_total_order_amount_view
WHERE
    EKSG = ?
    AND BESTELL_DAT = ?
    AND LIEFER_DAT = ?
""", List(eksg,orderDay,deliveryDayFrom))
    } else {("""
SELECT 
    LIEF_NR, NAME, LAGER_NR, AMOUNT, KG, STK
FROM 
    zb_total_order_amount_view
WHERE
    EKSG = ?   
    AND LIEFER_DAT = ?
""",List(eksg,deliveryDayFrom)) 
  }
      _load(sql,list )
  }
   

																
  def loadPart(eksg: String, supplier: List[String], orderDay: java.util.Date, deliveryDayFrom: java.util.Date, deliveryDayUntil: java.util.Date, ph: String) = { 
	 val ( sql, list) = if( orderDay!= null  ){ ("""
SELECT 
    LIEF_NR, NAME, LAGER_NR, AMOUNT, KG, STK
FROM 
    zb_total_order_amount_view
WHERE
    EKSG = ?
    AND BESTELL_DAT = ?
    AND LIEFER_DAT between ? AND ?
    AND LIEF_NR in (
"""+ ph + ")", List(eksg, orderDay, deliveryDayFrom, deliveryDayUntil) ::: supplier)
    } else {("""
SELECT 
    LIEF_NR, NAME, LAGER_NR, AMOUNT, KG, STK
FROM 
    zb_total_order_amount_view
WHERE
    EKSG = ?    
    AND LIEFER_DAT between ? AND ?
    AND LIEF_NR in (
"""+ ph + ")", List(eksg, deliveryDayFrom, deliveryDayUntil) ::: supplier) 
  }
      _load(sql,list )
  }
 
  def loadPartOneDay(eksg: String, supplier: List[String], orderDay: java.util.Date, deliveryDayFrom: java.util.Date, ph: String) = {
	 val ( sql, list) = if( orderDay!= null  ){ ("""
SELECT 
    LIEF_NR, NAME, LAGER_NR, AMOUNT, KG, STK
FROM 
    zb_total_order_amount_view
WHERE
    EKSG = ?
    AND BESTELL_DAT = ?
    AND LIEFER_DAT = ?
    AND LIEF_NR in (
"""+ ph + ")", List(eksg,orderDay,deliveryDayFrom)::: supplier)
    } else {("""
SELECT 
    LIEF_NR, NAME, LAGER_NR, AMOUNT, KG, STK
FROM 
    zb_total_order_amount_view
WHERE
    EKSG = ?  
    AND LIEFER_DAT = ?
    AND LIEF_NR in (
"""+ ph + ")", List(eksg,deliveryDayFrom)::: supplier)
  }
      _load(sql,list )
  }
  
  def save() = {}
  def save(entitiy: ToaEntry) = {}
  def update(entity: ToaEntry) = {}
 
}

@serializable
case class ToaEntry(var supplNo: Int, var whNo: Int, var toaSum: BigDecimal, var name:String, var kg:BigDecimal, var stk:Int)extends Persistable[ToaEntry]{
	val tablename = "zb.tmp_mbo"
}