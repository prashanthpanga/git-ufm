package net.metrosystems.base.util

import net.metrosystems.base.persistence.DBGlue
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.ValidFromTo
import java.sql.{ CallableStatement, Connection, ResultSet, SQLException, Types }
import net.metrosystems.base.web.RootApp
import scala.collection.mutable.ListBuffer
import java.util.Date
import java.util.concurrent.TimeUnit
import java.util.Calendar

@serializable
class HolidayUtil extends DBGlue[java.util.Date] {

	log.debug("call HolidayUtil")

	def defaultMapping = (rs: ResultSet) => (rs.getDate("holiday"))

	def load(id: Int) = _load("", List(id)).head
	def save() = {}
	def update() = {}
	def save(entity: java.util.Date) = {}
	def loadAll() = _load("", Nil)

	//IM20664905 sysdate is replaced with toValidFrom and the order of parameters changed
	def loadStoreHoliday(toValidFrom: java.util.Date, toValidUntil: java.util.Date, hier_lfd: Int) = {
		val (sql, list) = ("""SELECT TRUNC (? + (LEVEL - 1)) holiday 
                             FROM DUAL 
                            WHERE zb450k01.isholyday( trunc (? + (level - 1)), ? ) = 1 
                          CONNECT BY LEVEL <= ? - ? """, List(toValidFrom, toValidFrom, hier_lfd, toValidUntil, toValidFrom))
		_load(sql, list)
	}

	/**
	 * Loads all holidays 99 in an interval on all levels (salesline and store)
	 * @param toValidFrom - beginning of period to check
	 * @param toValidUntil - end of period to check
	 * @param hier_lfd - Pass none when on salesline level and some on store level
	 * @return Returns a list of dates which are holiday 99 from the given interval and for the given hier_lfd,
	 * or on the entire salesline if no hier_lfd is provided 
	 */
	def loadHolidays99(toValidFrom: java.util.Date, toValidUntil: java.util.Date, hier_lfd: Option[Int]) = {
		val (sql, list) = {
			if (hier_lfd.nonEmpty) {
				("""SELECT TRUNC (? + (LEVEL - 1)) holiday 
                             FROM DUAL 
                            WHERE zb450k01.chk_day_type_99( trunc (? + (level - 1)), ? ) = 1 
                          CONNECT BY LEVEL <= ? - ? """, List(toValidFrom, toValidFrom, hier_lfd.get, toValidUntil, toValidFrom))
			} else {
				("""SELECT TRUNC (? + (LEVEL - 1)) holiday 
                             FROM DUAL 
                            WHERE zb450k01.chk_day_type_99( trunc (? + (level - 1)) ) = 1 
                          CONNECT BY LEVEL <= ? - ? """, List(toValidFrom, toValidFrom, toValidUntil, toValidFrom))
			}
		}
		_load(sql, list)
	}

	def loadHolidays(toValidFrom: java.util.Date, toValidUntil: java.util.Date): ListBuffer[java.util.Date] = {
		log.debug("loadHolidays")
		var liResult = new ListBuffer[java.util.Date]()
		val con = RootApp.datasource.getConnection()

		/*
		   * Definition of general Holidyday
		   * bd100k00.GET_HEUTE_FEIERTAG (p_tem_date, p_ft (1=General Holiday), p_tage_woche, retcode) 
		   * */
		//procedure paramter 'J' changed to 'N' to exclude holiday type 99 because that type is treated separately
		val stmt = con.prepareCall("{call bd100k00.GET_HEUTE_FEIERTAG ( ? , ? , 7 , ?, 'N' )}")

		try {
			var currDateHoliday: Int = 0
			var tmp_date = toValidFrom

			while (tmp_date.getTime() <= toValidUntil.getTime()) {

				var i = 0
				stmt.setDate(1, DateUtil.toSqlDate(tmp_date))
				stmt.registerOutParameter(2, java.sql.Types.INTEGER)
				stmt.registerOutParameter(3, java.sql.Types.INTEGER)

				stmt.execute();

				currDateHoliday = stmt.getInt(2)

				if (currDateHoliday == 1) {
					liResult.+=:(tmp_date)
				}

				/* Interate next Day */
				tmp_date = DateUtil.getShiftedDay(tmp_date, 1)
			}

		} catch {
			case e: Exception =>
				log.error("problem on loading holiday on Country Level:" ,e)
				ListBuffer[java.util.Date]();
		} finally {
			if (con != null) con.close()
			if (stmt != null) stmt.close()
		}

		liResult
	}

}

