package net.metrosystems.base.persistence

import java.sql.ResultSet
import net.metrosystems.base.web.RootApp
import java.sql.Connection
import java.sql.DriverManager

trait DBGlue[T] extends RawORM {
	/**use only for integration tests*/
	var testMode = false

	def dbConnection: Connection = if (!testMode) RootApp.datasource.getConnection()
								   else customConnection

	var customConnection:Connection = _
	def defaultMapping: (ResultSet) => T

	def _save[L <: Any](sql: String, param: List[L]) = {
		execute(
			() => dbConnection,
			sql,
			param)
	}

	def _saveAndStayOpen[L <: Any](sql: String, param: List[L], con: java.sql.Connection) = {
		executeAndStayOpen(
			() => con,
			sql,
			param)
	}

	//def save(entity: T)

	def _load[L <: Any](sql: String, param: List[L], mapping: (ResultSet) => T = defaultMapping) = load[T](
		() => dbConnection,
		sql,
		param,
		mapping) //TODO shouldn't we use 'mapping' ???

	def _loadUntyped[Any](sql: String, param: List[Any], mapping: (ResultSet) => Any) = loadUntyped(
		() => dbConnection,
		sql,
		param,
		mapping)

	def load(id: Int): T
	def loadAll(): List[T]

	/**
	 * To execute the given sql to load the values with given dbConnection object.
	 * and given dbConnection will not be closed.
	 */
	def _loadAndStayOpen[L <: Any](sql: String, param: List[L], con: java.sql.Connection, mapping: (ResultSet) => T = defaultMapping) = loadWithCon[T](
		() => con,
		false,
		sql,
		param,
		mapping)

	/**
	 * To execute the given sql to load the values with given connection object.
	 * and given connection will be closed, after the DB operation.
	 */
	def _loadAndClose[L <: Any](sql: String, param: List[L], con: java.sql.Connection, mapping: (ResultSet) => T = defaultMapping) = loadWithCon[T](
		() => con,
		true,
		sql,
		param,
		mapping)

	def execute[L <: Any](sql: String, paramList: List[L], conn: Connection = dbConnection) {
		execute(() => conn, sql, paramList)
	}

}