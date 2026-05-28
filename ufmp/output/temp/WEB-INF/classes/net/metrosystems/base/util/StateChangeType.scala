package net.metrosystems.base.util

object StateChangeType extends Enumeration {
	val NONE = Value("NONE")
	val ADD = Value("ADD")
	val UPDATE = Value("UPDATE")
	val DELETE = Value("DELETE")
	
	/* Introduced for */
	val CLOSE = Value("CLOSE")
}
