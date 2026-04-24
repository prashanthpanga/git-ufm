package net.metrosystems.base.persistence

trait Persistable[T] extends RawORM {	
	val tablename: String
	
}