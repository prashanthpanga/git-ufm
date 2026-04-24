package net.metrosystems.base.util

trait StateChange {
  var changeType = StateChangeType.NONE;

  /* state change methods start */
  def setChangeType(state: StateChangeType.Value): Unit = {
    
    if (changeType == StateChangeType.DELETE) {
      //nothing to do
    } else  if (changeType == StateChangeType.CLOSE) {
      //nothing to do
    } else if (changeType == StateChangeType.ADD) {
      //nothing to do
    } else if (changeType == StateChangeType.UPDATE) {
      if (state == StateChangeType.DELETE) {
        changeType = state
      }
    } else if (changeType == StateChangeType.NONE) {
      changeType = state
    }
  } //end of setChangeType

  def getChangeType = changeType

  def hasStateChanged(): Boolean = {
    if (changeType != StateChangeType.NONE) {
      true;
    } else {
      false;
    }
  } //end of hasStateChanged

  def resetChangeType = { changeType = StateChangeType.NONE }
}