package net.metrosystems.base.web.component
//import org.odlabs.wiquery.ui.dialog.Dialog
//import org.odlabs.wiquery.core.javascript.JsScope
//import org.odlabs.wiquery.core.javascript.JsStatement
//import org.odlabs.wiquery.core.options.ListItemOptions
//import org.odlabs.wiquery.ui.core.JsScopeUiEvent
//import org.odlabs.wiquery.ui.dialog.Dialog
//import org.odlabs.wiquery.ui.dialog.DialogButton
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.navigation.paging.AjaxPagingNavigator
import org.apache.wicket.markup.html.WebPage
import org.apache.wicket.markup.html.navigation.paging.IPageable
import org.apache.wicket.markup.repeater.data.DataView
import org.apache.wicket.model._
import org.apache.wicket.extensions.ajax.markup.html.AjaxEditableLabel
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import scala.collection.mutable.HashMap
import link.MSIndicatingAjaxLink
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.validation.validator.RangeValidator
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.session.RootSession

class MSPreOrderPageNavigatorWithSizeControl[T, U](id: String, dv: DataView[T],
  entities: List[U with java.io.Serializable], sortByCaption: Boolean,
  captionFnct: (U) => String,
  selectGetterFnct: (U) => Boolean,
  selectSetterFnct: (U, Boolean) => Unit,panel:String="")
  extends AjaxPagingNavigator(id, dv.asInstanceOf[IPageable]) {
  
  lazy val modalWin = new ModalWindow("modalwin")
 /*commented for UFM-39*/
  // modalWin.setCookieName(id + "modalwin");

  //  modalWin.setPageCreator(new ModalWindow.PageCreator() {
  //    def createPage: WebPage = {
  //      lazy val result = new ColSelectDialog("ColSelector", "", "", entities, sortByCaption, captionFnct,
  //    		  selectGetterFnct, selectSetterFnct, modalWin);
  //      result
  //    }
  //  });
  // ----- commented out for testing ---------
  modalWin.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {
      target.add(dv.getParent())
      if(panel.equalsIgnoreCase("StoreQtyPanel")){
        target.appendJavaScript("$(document).ready(function(){highletTable();});")
      }else{
      target.appendJavaScript("$(document).ready(function(){highletTable();normalizeTable()});")  
      }
      
    }
  });
  // ----- commented out for testing ---------  
  modalWin.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
      target.add(dv.getParent())
      if(panel.equalsIgnoreCase("StoreQtyPanel")){
        target.appendJavaScript("$(document).ready(function(){highletTable();});")
      }else{
      target.appendJavaScript("$(document).ready(function(){highletTable();normalizeTable()});")  
      }
      true;
    }
  });
  this add modalWin

  val colSelectLnk = new MSIndicatingAjaxLink("colselectlnk") {
    @Override
    def onClick(target: AjaxRequestTarget) {
      modalWin.setTitle("Select the Columns you want to display:")
      modalWin.setUseInitialHeight(false);
      if (entities != null) {
        // ----- commented out for testing ---------
        modalWin.setContent(new ColSelectDialog(modalWin.getContentId, "Select", "", "", entities, sortByCaption, captionFnct,
          selectGetterFnct, selectSetterFnct, modalWin))
      }
      modalWin.show(target);
    }
  }
  colSelectLnk.setVisible(entities != null && entities.size > 0)
  this add colSelectLnk

  val sizeTextfield = new AjaxEditableLabel("sizefield", VarModel[Integer](dv.getItemsPerPage.toInt, (i: Integer) => dv.setItemsPerPage(i.toLong))) {
	getEditor().setRequired(true)
    getEditor().add(RangeValidator.minimum[Integer](1))
    override def onError(target: AjaxRequestTarget){
      getEditor().clearInput()      
      target.add(this)
    }
      
    override def onSubmit(target: AjaxRequestTarget) {
      super.onSubmit(target);
      val  currPage: Int =0
      dv.setCurrentPage(currPage);
     /*select user specific rows*/
      if (panel != "") {
        getSession().asInstanceOf[RootSession].captureAndSetUserPreferenceRowsinMap(panel, dv.getItemsPerPage.toString())
        getSession().asInstanceOf[RootSession].setUserPrefRowOnDB
      }
      val markup = dv.getParent().getParent().getMarkupId()
//      println("id is : " + markup)

      target.add(dv.getParent())
      if(panel.equalsIgnoreCase("StoreQtyPanel")){
        target.appendJavaScript("$(document).ready(function(){highletTable();});")
      }else{
      target.appendJavaScript("$(document).ready(function(){highletTable();normalizeTable()});")  
      }
      
      // select first Element AFTER the change of Amount of Rows per Page
      target.appendJavaScript("$('#"+markup+"').find('input[tabindex=1]').click()")

    }

  }
  sizeTextfield.setType(classOf[Integer]);
  sizeTextfield.add(RangeValidator.minimum[Integer](1))

  this add sizeTextfield

}