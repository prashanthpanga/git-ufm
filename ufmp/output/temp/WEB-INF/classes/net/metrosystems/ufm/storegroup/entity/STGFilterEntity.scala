package net.metrosystems.ufm.storegroup.entity
import scala.collection.mutable.ArrayBuffer

case class STGFilterEntity(var projektID: Int,
                           var puar: Int,
                           var proName: String,
                           var OrdType: String="") {

  var proNameWthStatus = ""
  var userId = ""
  var isFromVKPM = false
  var dcNr: String = ""
  var _dcList: ArrayBuffer[String] = ArrayBuffer[String]()

  /** To get/set the required dcList  */
  def dcList = _dcList
  def dcList_=(value: ArrayBuffer[String]): Unit = {
    val tmp = ArrayBuffer[String]()
    tmp.appendAll(value)
    _dcList = tmp
  }

  def getFilterQry = {
    var qry: StringBuffer = new StringBuffer("")
    if (puar != 0) qry.append("and g.eksg_xd_id =?")
    else qry.append("and 1=?")
    qry

    if (projektID != 0) qry.append("and g.projekt_xd_id = "+projektID )
    else qry.append("and (g.projekt_xd_id is null or g.projekt_xd_id =0)")
    if (!OrdType.isEmpty() || OrdType != null){
     if(OrdType.equalsIgnoreCase("Pre-Order"))
      {
        qry.append("and g.type = '"+OrdType+"'" )
      }else{
        qry.append(" and nvl(g.type,'Price') != 'Pre-Order'" )
      }
    }

  }

}