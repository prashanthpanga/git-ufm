//package net.metrosystems.test.tdo
//
//import scala.collection.JavaConversions.bufferAsJavaList
//import scala.collection.mutable.ListBuffer
//
//import org.apache.wicket.markup.html.tree.LinkTree
//
//import javax.swing.tree.{DefaultMutableTreeNode, DefaultTreeModel, TreeModel}
//import net.metrosystems.base.web.RootWebpage
//import net.metrosystems.base.web.component.panel.EmptyPanel
//
//class TreeTest extends RootWebpage {
//
//  def pageCaption(): String = { "Tree Test ... " }
//  def yellowPanel() = { new EmptyPanel("yellowPanel") }
//  def content(): String = { "TreeTest" }
//  def buttonPanel = new EmptyPanel("buttonPanel")
//
//  /*To do it the Wicket way, we use a mutable ListBuffer, where you have to create,
//   * add, replace or remove items from tree list.
//   * 
//   * First Article has to be description.
//   */
//  
//    var l1 = ListBuffer[Object]()
//  	var l2_1 = ListBuffer[Object]()
//  	var l2_2 = ListBuffer[Object]()
//  	var l3_1 = ListBuffer[Object]()
//  	var l3_2 = ListBuffer[Object]()
//  	var l4 = ListBuffer[Object]()
//  	
//  	l1.add("")
//  	l1.add(l2_1)
//  	l2_1.add("PUAR 1")
//  	l1.add(l2_2)
//  	l2_2.add("PUAR 2")
//  	l3_1.add("Description 1")
//  	l3_2.add("Description 2")
//  	l2_1.add(l3_1)
//  	l2_1.add(l3_2)
//  	l2_2.add(l3_1)
//  	l2_2.add(l3_2)
//  	l4.add("1.1.1111")
//  	l3_1.add(l4)
//  	l3_2.add(l4)
//  
//  var tree = new LinkTree("tree", createTreeModel(l1) )
//  add(tree)
//  tree.getTreeState().collapseAll()
//
//  def createTreeModel(li: ListBuffer[Object]):TreeModel  =  {
//
//    var rootNode = new DefaultMutableTreeNode(li.head)
//    add(rootNode, li.tail)
//    var model = new DefaultTreeModel(rootNode)
//    model
//  }
//
//  
//  def add(parent: DefaultMutableTreeNode, sub: ListBuffer[Object]) {
//    for (obj <- sub) {
//      if (obj.isInstanceOf[ListBuffer[_]]) {
//    	val li = obj.asInstanceOf[ListBuffer[Object]]
//        var child = new DefaultMutableTreeNode( li.head)
//        parent.add(child)
//        add(child, li.tail)
//      } else {
//        var child = new DefaultMutableTreeNode(obj)
//        parent.add(child)
//      }
//    }
//  }
//
//}