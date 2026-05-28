package net.metrosystems.test.stockassignshow

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.link.BookmarkablePageLink
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.ajax.markup.html.AjaxLink

class StockAssignStorePanel(id : String) extends Panel(id) {
  val storeForm = new Form("storeForm")
  val testLabel = new MSLabel("testLabel", VarModel("Article: 123456 Var: 1 Bdl.: 1 Subsys-art.-no.:3322134 Descr.: Orangen / orangefarben / Netz 2kg"))
  
  this add storeForm
  storeForm add testLabel
  
  this.add(new BookmarkablePageLink("backOk",classOf[StockAssignmentShow]))
  this.add(new BookmarkablePageLink("backCancel",classOf[StockAssignmentShow]))  
  this.add(new BookmarkablePageLink("calculate",classOf[StockAssignmentShow]))
  
  var toggleCollapse1 = new AjaxLink("toggleCollapse1") {
    def onClick(target: AjaxRequestTarget) {
      println("collapse1")
    }
    def onError(target: AjaxRequestTarget) {
      println("error")
    }
  }
  storeForm add toggleCollapse1

  
    /**
   *  Create a modal window component and add it to the Panel
   */
  var modal = new ModalWindow("modal")
//  modal.setInitialHeight(150)
//  modal.setInitialWidth(1000)
  add(modal)

  val modalpanel = new StockAssignStoreDetailShowcase(modal: ModalWindow, modal.getContentId)
  modal.setContent(modalpanel)
  modal.setTitle("Store Details")
  modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {}
  })

  var storeDetailLnk = new AjaxLink("storeDetailLnk") {
    def onClick(target: AjaxRequestTarget) {
      openModal(target)
    }
    def onError(target: AjaxRequestTarget) {
      println("error")
    }
  }
  storeForm add storeDetailLnk

  def openModal(target: AjaxRequestTarget) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }

}