package net.metrosystems.base.web.component.panel

import scala.collection.JavaConversions.seqAsJavaList
import org.apache.wicket.ajax.{AjaxEventBehavior, AjaxRequestTarget}
import org.apache.wicket.ajax.markup.html.form.AjaxButton
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.WebMarkupContainer
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.list.{ListItem, ListView}
import org.apache.wicket.markup.html.panel.Panel
import net.metrosystems.base.web.component.data.SelectableEntity
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.model.VarModel
import org.apache.wicket.AttributeModifier
import net.metrosystems.base.web.component.button.MSAjaxButton

class TogglePanel[T](id: String,
  entityList: List[SelectableEntity[T]],
  getEntityCaption: (T) => String,
  elementsPerLine: Int,
  modalWin: ModalWindow) extends Panel(id) {
  val spittetList = entityList.grouped(elementsPerLine).toList
  val form = new Form("mform")
  val wmc = new WebMarkupContainer("wmc")
  wmc.setOutputMarkupId(true)
  wmc add (new ListView[List[SelectableEntity[T]]]("rows", spittetList) {
    def populateItem(item: ListItem[List[SelectableEntity[T]]]) {
      val rowList = item.getModelObject()
      item.add(new ListView[SelectableEntity[T]]("rowitems", rowList) {
        def populateItem(item: ListItem[SelectableEntity[T]]) {
          val entity = item.getModelObject();
          val togglecell = new WebMarkupContainer("togglecell")
          togglecell.setOutputMarkupId(true)
          val cap = MSLabel("caption", VarModel(getEntityCaption(entity.entity)))
          togglecell.add(new AjaxEventBehavior("onclick") {
            def onEvent(target: AjaxRequestTarget) {
              entity.selection_=(!entity.selection)
              //              //              println("entity: " + entity)
              //              //              rowList.foreach(println(_))
              //              //              entityList.foreach(println(_))
              val togstatus = if (entity.selection) "toggleon" else "toggleoff"
              togglecell.add(new AttributeModifier("class", togstatus));
              //              target.add(togglecell);
              target.add(togglecell)
            }
          })
          togglecell add cap
          val togstatus = if (entity.selection) "toggleon" else "toggleoff"
          togglecell.add(new AttributeModifier("class", togstatus));
          item add togglecell
          //          val link = new AjaxLink("link") {
          //            def onClick(target: AjaxRequestTarget) {
          //              entity.selection_=(!entity.selection)
          //              //              println("entity: " + entity)
          //              //              rowList.foreach(println(_))
          //              //              entityList.foreach(println(_))
          //              val togstatus = if (entity.selection) "toggleon" else "toggleoff"
          //              togglecell.add(new SimpleAttributeModifier("class", togstatus));
          //              target.add(togglecell);
          //            }
          //            override def onComponentTagBody(markupStream: MarkupStream, openTag: ComponentTag) {
          //              replaceComponentTagBody(markupStream, openTag, entity.name)
          //            }
          //          }
          //          togglecell.add(new AjaxEventBehavior("onclick") {
          //            def onEvent(target: AjaxRequestTarget) {
          //              link onClick(target)
          //              target.add(togglecell)
          //            }
          //          })
          //          link.setOutputMarkupId(true)
          //          //          link add(MSLabel("capt", entity.name  ))
          //          val togstatus = if (entity.selection) "toggleon" else "toggleoff"
          //          link.add(new SimpleAttributeModifier("class", togstatus));
          //          togglecell add link

        }
      })
    }
  });
  //  form add wmc

  wmc add ( MSAjaxButton("submit",
    (target: AjaxRequestTarget, form: Form[_]) => {
      modalWin.close(target)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      modalWin.close(target)
    }) )
  
  wmc add ( MSAjaxButton("none",
    (target: AjaxRequestTarget, form: Form[_]) => {
      entityList.foreach((sel: SelectableEntity[T]) => sel.selection_=(false))
      target.add(wmc)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      target.add(wmc)
      modalWin.close(target)
    }) )
  
  wmc add ( MSAjaxButton("all",
    (target: AjaxRequestTarget, form: Form[_]) => {
      entityList.foreach((sel: SelectableEntity[T]) => sel.selection_=(true))
      target.add(wmc)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      target.add(wmc)
    }))
  wmc add ( MSAjaxButton("viceversa",
    (target: AjaxRequestTarget, form: Form[_]) => {
      entityList.foreach((sel: SelectableEntity[T]) => sel.selection_=(!sel.selection))
      target.add(wmc)
    },
    (target: AjaxRequestTarget, form: Form[_]) => {
      target.add(wmc)
    }))
  form add wmc
  this add form
}