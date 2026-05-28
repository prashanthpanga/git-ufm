package net.metrosystems.test.stockassignshow

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.link.BookmarkablePageLink
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.RootWebpage
import net.metrosystems.base.web.component.panel.EmptyPanel
import org.apache.wicket.ajax.markup.html.AjaxLink

class StockAssignmentShow extends RootWebpage {

  def pageCaption(): String = { "Stock Assignment Showcase" }

  def yellowPanel(): Panel = { new StockAssignmentFilter("yellowPanel") }

  def content(): String = { "Stock Assignment Showcase" }
  
  def buttonPanel = new EmptyPanel("buttonPanel")

  //  def getPage(): Page = { null }

  this.add(new BookmarkablePageLink("storeScreenLnk",classOf[StockAssignStoreScreen]))
  
  /**
   *  Create a modal window component and add it to the Panel
   */
  var modal = new ModalWindow("modal")
//  modal.setInitialHeight(400)
//  modal.setInitialWidth(1000)
  add(modal)

  val modalpanel = new StockAssignStockDetailShowcase(modal: ModalWindow, modal.getContentId)
  modal.setContent(modalpanel)
  modal.setTitle("Stock Details")
  modal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {}
  })
  modal.setAutoSize(true)

/**
 * modalfilter for a modal panel for filtering the article list  
 */
    var filtermodal = new ModalWindow("filtermodal")
//  modal.setInitialHeight(400)
//  modal.setInitialWidth(1000)
  add(filtermodal)

  val modalfilterpanel = new ArtListFilter(filtermodal: ModalWindow, filtermodal.getContentId)
  filtermodal.setContent(modalfilterpanel)
  filtermodal.setTitle("Article Filter")
  filtermodal.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {}
  })
  filtermodal.setAutoSize(true)


  var articleFilterLnk = new AjaxLink("articleFilterLnk") {
    def onClick(target: AjaxRequestTarget) {
      openArticleFilter(target)
    }
    def onError(target: AjaxRequestTarget) {
      println("error")
    }
  }
  this add(articleFilterLnk)

  
  var availableStockLnk = new AjaxLink("availableStockLnk") {
    def onClick(target: AjaxRequestTarget) {
      openModal(target)
    }
    def onError(target: AjaxRequestTarget) {
      println("error")
    }
  }
  this add(availableStockLnk)

    var availableStockLnk2 = new AjaxLink("availableStockLnk2") {
    def onClick(target: AjaxRequestTarget) {
      openModal(target)
    }
    def onError(target: AjaxRequestTarget) {
      println("error")
    }
  }
  this add(availableStockLnk2)

    var availableStockLnk3 = new AjaxLink("availableStockLnk3") {
    def onClick(target: AjaxRequestTarget) {
      openModal(target)
    }
    def onError(target: AjaxRequestTarget) {
      println("error")
    }
  }
  this add(availableStockLnk3)

    var availableStockLnk4 = new AjaxLink("availableStockLnk4") {
    def onClick(target: AjaxRequestTarget) {
      openModal(target)
    }
    def onError(target: AjaxRequestTarget) {
      println("error")
    }
  }
  this add(availableStockLnk4)

  def openModal(target: AjaxRequestTarget) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    modal.show(target)
  }

  def openArticleFilter(target: AjaxRequestTarget) {
    target.appendJavaScript("Wicket.Window.unloadConfirmation = false;");
    filtermodal.show(target)
  }

}