package net.metrosystems.ufm.pricemaintenance.entity

import java.util.Date
import scala.annotation.serializable
import net.metrosystems.base.util.DateUtil.getQueryDate
import net.metrosystems.base.util.UFMLogger.log
import net.metrosystems.ufm.common.util.UFMUtils
import java.math.BigDecimal

@serializable
case class PMSelFilterEntity(var puar: Int,
  var validFrom: Date,
  var bubpToCB: Boolean,
  var artNos: String,
  var artDesc: String,
  var supNos: String,
  var supName: String) {

  var userID = ""
  var puarId = 0
  var currValidFrom: String = null

  def getArtDesClause()=  {
    var resultQuery = new StringBuffer()
    resultQuery.append("   AND (to_date('" + currValidFrom + " ') between art.gueltig_ab AND art.gueltig_bis ) ")
    resultQuery.append("   AND(to_date('" + currValidFrom + " ') between var.gueltig_ab AND var.gueltig_bis ) ")
    resultQuery
  }

  def getClause(): StringBuffer = {
    var resultQuery = new StringBuffer()
    /**puar is given*/
    if (puar != 0) {
      resultQuery.append("   AND  art.urb_eksg= " + puar);
    }
    /**valid From is given*/
    if (validFrom != null && currValidFrom != null) {
      log.info("DateUtil.toSqlDate(validFrom) in PMSelFilterEntity: " + currValidFrom)
     
      resultQuery.append("   AND ((to_date('" + currValidFrom + " ')  BETWEEN preis.gueltig_ab AND preis.gueltig_bis) OR preis.gueltig_ab >= to_date('" + currValidFrom + "'))")
      resultQuery.append("   AND (( to_date('" + currValidFrom + " ') BETWEEN liallg.gueltig_ab AND liallg.gueltig_bis) OR liallg.gueltig_ab >= to_date('" + currValidFrom + "'))")
      resultQuery.append("   AND (( to_date('" + currValidFrom + " ') BETWEEN art.gueltig_ab AND art.gueltig_bis) OR art.gueltig_ab >= to_date('" + currValidFrom + "'))")
      resultQuery.append("   AND (( to_date('" + currValidFrom + " ') BETWEEN var.gueltig_ab AND var.gueltig_bis) OR var.gueltig_ab >= to_date('" + currValidFrom + "'))")
      resultQuery.append("   AND (( to_date('" + currValidFrom + " ') BETWEEN sperr.gueltig_ab AND sperr.gueltig_bis) OR sperr.gueltig_ab >= to_date('" + currValidFrom + "'))")
    }
    /**article no's is given*/
    artNos = checkSpecialCahracters(artNos)
    if (artNos == null || artNos.trim.equals("")) {
      resultQuery.append(" ")
    } else if (artNos.contains("=") || artNos.contains("<") || artNos.contains(">")) {
      resultQuery.append(" AND art.art_nr  " + artNos.trim())
    } else if (artNos.contains("%")) {
      resultQuery.append(" AND art.art_nr LIKE '" + artNos);
      resultQuery.append("'");
    } else {
      resultQuery.append(" AND art.art_nr IN( " + UFMUtils.doSplit(artNos) + ")")
    }

    /**article description is given*/
    if (artDesc == null || artDesc.trim.equals("")) {
      resultQuery.append(" ")
    } else if (artDesc.contains("<") || artDesc.contains(">") || artDesc.contains("=")) {
      if (artDesc.contains("<=")) {
        resultQuery.append(" AND UPPER(art.art_bez) <= '" + artDesc.replaceAll("<=", "").toUpperCase());
        resultQuery.append("'");
      } else if (artDesc.contains(">=")) {
        resultQuery.append(" AND UPPER(art.art_bez) >= '" + artDesc.replaceAll(">=", "").toUpperCase());
        resultQuery.append("'");
      } else if (artDesc.contains("<")) {
        resultQuery.append(" AND UPPER(art.art_bez) < '" + artDesc.replaceAll("<", "").toUpperCase());
        resultQuery.append("'");
      } else if (artDesc.contains(">")) {
        resultQuery.append(" AND UPPER(art.art_bez) > '" + artDesc.replaceAll(">", "").toUpperCase());
        resultQuery.append("'");
      } else if (artDesc.contains("=")) {
        resultQuery.append(" AND UPPER(art.art_bez) = '" + artDesc.replaceAll("=", "").toUpperCase());
        resultQuery.append("'");
      }
    } else if (artDesc.contains("%")) {
      resultQuery.append(" AND UPPER(art.art_bez) LIKE '" + artDesc.toUpperCase());
      resultQuery.append("'");
    } else {
      resultQuery.append(" AND UPPER(art.art_bez) = '" + artDesc.toUpperCase());
      resultQuery.append("'");
    }

    /**supplier no's is given*/
    supNos = checkSpecialCahracters(supNos)
    if (supNos == null || supNos.trim.equals("")) {
      resultQuery.append(" ")
    } else if (supNos.contains("=") || supNos.contains("<") || supNos.contains(">")) {
      resultQuery.append(" AND li.lief_nr " + supNos.trim())
    } else if (supNos.contains("%")) {
      resultQuery.append(" AND li.lief_nr LIKE '" + supNos);
      resultQuery.append("'");
    } else {
      resultQuery.append(" AND li.lief_nr IN( " + UFMUtils.doSplit(supNos) + ")")
    }

    /**supplier description given*/
    if (supName == null || supName.trim.equals("")) {
      resultQuery.append(" ")
    } else if (supName.contains("<") || supName.contains(">") || supName.contains("=")) {
      if (supName.contains("<=")) {
        resultQuery.append(" AND UPPER(li.match_name) <= '" + supName.replaceAll("<=", "").toUpperCase());
        resultQuery.append("'");
      } else if (supName.contains(">=")) {
        resultQuery.append(" AND UPPER(li.match_name) >= '" + supName.replaceAll(">=", "").toUpperCase());
        resultQuery.append("'");
      } else if (supName.contains("<")) {
        resultQuery.append(" AND UPPER(li.match_name) < '" + supName.replaceAll("<", "").toUpperCase());
        resultQuery.append("'");
      } else if (supName.contains(">")) {
        resultQuery.append(" AND UPPER(li.match_name) > '" + supName.replaceAll(">", "").toUpperCase());
        resultQuery.append("'");
      } else if (supName.contains("=")) {
        resultQuery.append(" AND UPPER(li.match_name) = '" + supName.replaceAll("=", "").toUpperCase());
        resultQuery.append("'");
      }
    } else if (supName.contains("%")) {
      resultQuery.append(" AND UPPER(li.match_name) LIKE '" + supName.toUpperCase());
      resultQuery.append("'");
    } else {
      resultQuery.append(" AND UPPER(li.match_name) = '" + supName.toUpperCase());
      resultQuery.append("'");
    }
    resultQuery
  }

  def checkSpecialCahracters(artNrs: String) = {
    var result = artNrs
    if (artNrs != null && (artNrs.contains(";") || artNrs.contains(",") || artNrs.contains(" "))) {
      result = artNrs.replaceAll("[<>=%]", "");
    }
    result
  } //end of checkSpecialCahracters

  //calculates price in DM from Price in EURO
  def euroPrice(price: String): BigDecimal = {
    if (price != null) new BigDecimal(new BigDecimal(price).doubleValue() * 1.95583).setScale(4, BigDecimal.ROUND_HALF_UP) else null
  }

}//end of PMSelFilterEntity
