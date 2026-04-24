package net.metrosystems.base.web.component

import scala.annotation.serializable
import scala.collection.JavaConversions.seqAsJavaList
import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel
import org.apache.wicket.markup.repeater.Item
import org.apache.wicket.markup.repeater.data.{DataView, ListDataProvider}
import org.apache.wicket.model.ResourceModel
import net.metrosystems.base.web.component.checkbox.MSCheckBox
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.model.StringResourceModel
import net.metrosystems.base.web.component.button.MSAjaxButton
import net.metrosystems.base.web.session.RootSession
import net.metrosystems.base.util.UFMLogger.log

/** selectGetter/ setter is usually bound to the isVisible of the Ajaxlink / MSLabel which is the header for sorting /display 
 * 
 */
@serializable 
class ColSelectDialog[T ](id: String, title: String = "SelectDialog", headline: String = "", footline: String = "",
  entities: List[T with java.io.Serializable], sortByCaption: Boolean,
  captionFnct: (T) => String, 
  selectGetterFnct: (T) => Boolean, 
  selectSetterFnct: (T, Boolean) => Unit,
  modalWin: ModalWindow) extends Panel(id) {

//    }

  this setOutputMarkupId (true)

  val form = new Form("form")
  form.setOutputMarkupId(true);
  def sortedEntities()  = if (sortByCaption) { 
    entities.sortWith((a: T, b: T) => captionFnct(a) < captionFnct(b))
  } else {
    entities
  }
  
  val ldv = new ListDataProvider(sortedEntities);
  val colSelectDV = new DataView[T with java.io.Serializable]("colselectdv", ldv) {
    def populateItem(item: Item[T with java.io.Serializable]) {
      val entity = item.getModelObject
      val caption = captionFnct(entity)
      /* QC 21031 fix*/
      //item.add(MSLabel("caption", new ResourceModel(caption)));
      item.add(MSLabel("caption",new StringResourceModel(caption, this, null, getLocale())));
      item.add(MSCheckBox("bool", VarModel( selectGetterFnct(entity), selectSetterFnct(entity, _:Boolean) ) ));
    }
  }
  form add colSelectDV

  form add ( MSAjaxButton("submit",
    (target: AjaxRequestTarget, form: Form[_]) => {
      try {
        getSession().asInstanceOf[RootSession].setUserPreferencesInDB
      } catch {
        case th: Throwable => log.error("Error occured while setting the user preferences in database", th)
      }
      modalWin.close(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      modalWin.close(target)
    }))

  this add form;
}