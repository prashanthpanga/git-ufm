package net.metrosystems.test.mfr

import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.model.Model

import net.metrosystems.base.web.{RootApp, RootWebpage}
import net.metrosystems.base.web.component.button.MSButton
import net.metrosystems.base.web.component.panel.EmptyPanel

class TestGlue extends RootWebpage {

  def pageCaption(): String = { "Test Glue" }
  def yellowPanel(): Panel = { new EmptyPanel("yellowPanel") }
  def buttonPanel = new EmptyPanel("buttonPanel")

  val form = new Form("form")
  val button = new MSButton("button", new Model("Get Data")) {
   override def onSubmit() {
      println("onClick")
      submit
    }
  }
  add(form)
  form.add(button)

  
  def submit {
//      println("in submit")
//	  val entity = new StockAssignmentEntity()
//	  val a = entity.load(151)
//	  println(a)
      
    val con = RootApp.datasource.getConnection()
    try {
//      var st = con.prepareStatement("SELECT EKSG FROM ZB_TEST where eksg = 151")
      var st = con.prepareStatement("SELECT to_char(SYSDATE,'DY') from dual")      
//    	var st = con.prepareStatement("SELECT EKSG FROM ZB_EKSG_XD where eksg = 151 and kz_aktiv = 1 and eksg = 151 and eksg = 151 and eksg = 151 and eksg = 151")      
      println(st)
//      var st = con.prepareStatement("SELECT PUAR FROM ZB_STOCK_ASSIGNMENT_FILTER where puar = 151")
      try {
        val result = st.executeQuery()
        println("vor While: " +result)
        while (result.next) {
//          println(result.getInt(1))
          println(result.getString(1))          
        }
      } finally {
        st.close
      }
    } finally {
      con.close
    }
  }

}