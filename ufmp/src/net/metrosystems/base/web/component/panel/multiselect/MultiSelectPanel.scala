package net.metrosystems.base.web.component.panel.multiselect

import scala.annotation.serializable

import org.apache.wicket.ajax.AjaxRequestTarget
import org.apache.wicket.ajax.form.AjaxFormComponentUpdatingBehavior
import org.apache.wicket.extensions.ajax.markup.html.modal.ModalWindow
import org.apache.wicket.markup.html.form.Form
import org.apache.wicket.markup.html.panel.Panel

import net.metrosystems.base.web.component.data.SelectableEntity
import net.metrosystems.base.web.component.label.MSLabel
import net.metrosystems.base.web.component.link.MSAjaxLink
import net.metrosystems.base.web.component.panel.TogglePanel
import net.metrosystems.base.web.component.textfield.MSRichGenTextField
import net.metrosystems.base.web.model.VarModel

/**
 *
 * a Textbox which works like the Textbox in Windoof Printing Dialog
 * which accepts  separate No, Ranges and * e.g. 1;3;7-9;14
 * and
 * a link which opens a Dialog for selection via GUI Toggle Buttons.
 *
 * The list of Entities is asumed to be already ordered correctly (Mandatory!!!)
 * Further the lists elements havte to be unique in the getEntityCaption Function Result!
 *
 * @author Marcus.Bosten
 *
 */
@serializable
class MultiSelectPanel[T](id: String,
  labelCaption: String, linkCaption: String = "...",
  var entityList: List[SelectableEntity[T]],
  getEntityCaption: (T) => String,
  elemPerLine: Int,
  ajaxUpdateFct: (AjaxRequestTarget) => Unit) extends Panel(id) {

  val form = new Form("modalwinform")
  form add (MSLabel("selectcaption", VarModel(labelCaption)))

  val textField = MSRichGenTextField("selecttxt", VarModel(getSelectionExpression, setSelectionExpression))
  textField.add(new AjaxFormComponentUpdatingBehavior("onblur") {
    override def onUpdate(target: AjaxRequestTarget) {
      target.add(textField);
      ajaxUpdateFct(target)
    }
  });
  form add textField

  // Modal Dialog for Column Selection....
  lazy val modalWin = new ModalWindow("modalwin")
  modalWin.setCssClassName("dialog")
  //  modalWin.setInitialWidth(790)
  //  modalWin.setInitialHeight(600)
  modalWin.setResizable(true)

  lazy val tp = new TogglePanel(modalWin.getContentId, entityList, getEntityCaption, elemPerLine, modalWin)
  modalWin.setContent(tp)
  modalWin.setWindowClosedCallback(new ModalWindow.WindowClosedCallback() {
    def onClose(target: AjaxRequestTarget) = {
      //      entityList.foreach(println(_))	
      target.add(textField)
      ajaxUpdateFct(target)
    }
  });
  modalWin.setCloseButtonCallback(new ModalWindow.CloseButtonCallback() {
    def onCloseButtonClicked(target: AjaxRequestTarget) = {
      target.add(textField)
      ajaxUpdateFct(target)
      true;
    }
  });
  form add modalWin

  val link = MSAjaxLink("selectlink", (target: AjaxRequestTarget) => modalWin.show(target)) 
  form add MSLabel("selectlinkcaption", VarModel(linkCaption))
  form add link

  this add form

  /**
   * finds the String wich represents the current selection based on List selection
   */
  def getSelectionExpression(): String = {
    // rule: 	two or more elements in List order which are selected will be represented as range
    // 		a selected element which is preceed and folloed by an unselected element is shown as separate element
    def find(li: List[SelectableEntity[T]], listOfMatch: List[SelectableEntity[T]]): String = {
      val rawresult = if (li.size > 0) {
        val currentT = li.head
        def handle(matches: List[SelectableEntity[T]]) = {
          val eval = if (matches.size == 0) {
            // this and the preceeder are both not selected
            ""
          } else if (matches.size == 1) {
            // preceder was selected, this is not => preceeder was a single value
            getEntityCaption(matches.head.entity) + ";"
          } else {
            // we have more that one element selected before - so a Range ends on preceeder     
            if (matches.size == entityList.size) {
              // a Range for all elements            	
              "*"
            } else {
              //              println("sie of range / entitylist:" + range.size + " / " + entityList.size)
              getEntityCaption(matches.reverse.head.entity) + "-" + getEntityCaption(matches.head.entity) + ";"
            }
          }
          eval + find(li.tail, Nil)
        }

        if (currentT.selection) {
          // in the case that last is selected ...
          if (li.tail.size > 0) {
            find(li.tail, currentT :: listOfMatch)
          } else {
            handle(listOfMatch)
          }
        } else {
          handle(listOfMatch)
        }
      } else {
        ""
      }
      val result = if (rawresult.endsWith(";")) rawresult.substring(0, rawresult.length - 1) else rawresult
      result
    }
    // add an empty elem at the end, by that it is ensured that the evaluation is proper
    val dummy = new SelectableEntity[T](entityList.head.entity, false)
    val buf = entityList.reverse.::(dummy)
    find(buf.reverse, Nil)
  }
  /**
   * updates the List selection as described in the String expression in TextField
   * separator is ;
   * each separate item (eiter a list or a single vlaue) is called a chunk
   * @param str
   */
  def setSelectionExpression(str: String) {

    if (str == null) { // null means nothing
      for (entity: SelectableEntity[T] <- entityList) entity.selection_=(false)
    } else if (str.contains('*')) {
      for (entity: SelectableEntity[T] <- entityList) entity.selection_=(true)
    } else {
      // splitt str on  ; itereate over all 
      //	(user might not order and find out if chunk was a single value or a range and build accrodingly ...    	
   
      entityList.foreach(_.selection_=(false))
      def updateForChunk(chunks: List[String]) {

        val currChunk = chunks.head.trim.toString;
        val (left: String, right: String) =
          if (currChunk.contains("-")) {
            val chunkElements = currChunk.split('-').toList
            (chunkElements.head.trim, chunkElements.tail.head.trim);
          } else {
            (currChunk, currChunk);
          };

        var isInRange = false;

        //        for (e: SelectableEntity[T] <- entityList) {
        //          if (left == getEntityCaption(e.entity)) {
        //            isInRange = true
        //          }
        //          if (isInRange) {
        //            e.selection_=(true)
        //          } else {
        //            e.selection_=(false)
        //          }
        //          if (right == getEntityCaption(e.entity)) {
        //            isInRange = false
        //          }
        //        }
        // THe next two lines do the same as the comment before
        // the takeWhile wil not work, because in takeWhile((e: SelectableEntity[T]) => getEntityCaption(e.entity) == right) 
        //  the right border will not be in the list
        entityList.dropWhile((e: SelectableEntity[T]) => getEntityCaption(e.entity) != left)
          .reverse.dropWhile((e: SelectableEntity[T]) => getEntityCaption(e.entity) != right).foreach(_.selection_=(true))
       
          if (chunks.tail.size > 0) {
          updateForChunk(chunks.tail)
        }
      }

      val chunkList = str.split(";").toList
      updateForChunk(chunkList)
    }
  }
}