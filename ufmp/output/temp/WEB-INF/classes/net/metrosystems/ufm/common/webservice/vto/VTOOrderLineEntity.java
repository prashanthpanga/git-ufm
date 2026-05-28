package net.metrosystems.ufm.common.webservice.vto;

import java.math.BigDecimal;

import javax.xml.bind.annotation.XmlType;

@XmlType(propOrder = { "glnBuyer", "orderNo", "ean", "eanKZ", "articleNoLief",
		"subSysArticleNo", "roundedQty", "verpArticle", "articleNo",
		"variantNo", "bundleNo", "articleDescription", "sortenText",
		"groessenText", "buyingPriceEuro", "orderFactor", "multiple",
		"roundedBuyingUnit", "mrp", "vat" })
public class VTOOrderLineEntity {
	private Long glnBuyer;
	private Long orderNo;
	private Long ean;
	private int eanKZ;
	private int articleNoLief;
	private int subSysArticleNo;
	private BigDecimal roundedQty;
	private String verpArticle;
	private int articleNo;
	private int variantNo;
	private int bundleNo;
	private String articleDescription;
	private String sortenText;
	private String groessenText;
	private BigDecimal buyingPriceEuro;
	private BigDecimal orderFactor;
	private String multiple;
	private BigDecimal roundedBuyingUnit;
	private BigDecimal mrp;
	private BigDecimal vat;

	public VTOOrderLineEntity() {
		super();
		// TODO Auto-generated constructor stub
	}

	public VTOOrderLineEntity(Long gln_buyer, Long orderNum,
			Long eanNum, int eanKZNum, int artNumLief,
			int subSysArticleNum, BigDecimal roundedQuantity, String verpArt,
			int artNum, int varNum, int bdlNum, String artDesc,
			String sortText, String grossText, BigDecimal buyingPrEuro,
			BigDecimal ordFactor, String multi, BigDecimal roundedBU, BigDecimal artMRP,
			BigDecimal artVAT) {
		super();
		glnBuyer = gln_buyer;
		orderNo = orderNum;
		ean = eanNum;
		eanKZ = eanKZNum;
		articleNoLief = artNumLief;
		subSysArticleNo = subSysArticleNum;
		roundedQty = roundedQuantity;
		verpArticle = verpArt;
		articleNo = artNum;
		variantNo = varNum;
		bundleNo = bdlNum;
		articleDescription = artDesc;
		sortenText = sortText;
		groessenText = grossText;
		buyingPriceEuro = buyingPrEuro;
		orderFactor = ordFactor;
		multiple = multi;
		roundedBuyingUnit = roundedBU;
		mrp = artMRP;
		vat = artVAT;

	}

	public Long getGLNBuyer() {
		return glnBuyer;
	}

	public void setGLNBuyer(Long gln_buyer) {
		this.glnBuyer = gln_buyer;
	}

	public Long getOrderNo() {
		return orderNo;
	}

	public void setOrderNo(Long orderNum) {
		this.orderNo = orderNum;
	}

	public Long getEan() {
		return ean;
	}

	public void setEan(Long eanNum) {
		this.ean = eanNum;
	}

	public int getEanKZ() {
		return eanKZ;
	}

	public void setEanKZ(int eanKZNum) {
		this.eanKZ = eanKZNum;
	}

	public int getArticleNoLief() {
		return articleNoLief;
	}

	public void setArticleNoLief(int artNumLief) {
		this.articleNoLief = artNumLief;
	}

	public int getSubSysArticleNo() {
		return subSysArticleNo;
	}

	public void setSubSysArticleNo(int subSysArticleNum) {
		this.subSysArticleNo = subSysArticleNum;
	}

	public BigDecimal getRoundedQty() {
		return roundedQty;
	}

	public void setRoundedQty(BigDecimal roundedQuantity) {
		this.roundedQty = roundedQuantity;
	}

	public String getVerpArticle() {
		return verpArticle;
	}

	public void setVerpArticle(String verpArt) {
		this.verpArticle = verpArt;
	}

	public int getArticleNo() {
		return articleNo;
	}

	public void setArticleNo(int artNum) {
		this.articleNo = artNum;
	}

	public int getVariantNo() {
		return variantNo;
	}

	public void setVariantNo(int varNum) {
		this.variantNo = varNum;
	}

	public int getBundleNo() {
		return bundleNo;
	}

	public void setBundleNo(int bdlNum) {
		this.bundleNo = bdlNum;
	}

	public String getArticleDescription() {
		return articleDescription;
	}

	public void setArticleDescription(String artDesc) {
		this.articleDescription = artDesc;
	}

	public String getSortenText() {
		return sortenText;
	}

	public void setSortenText(String sortText) {
		this.sortenText = sortText;
	}

	public String getGroessenText() {
		return groessenText;
	}

	public void setGroessenText(String grossText) {
		this.groessenText = grossText;
	}

	public BigDecimal getBuyingPriceEuro() {
		return buyingPriceEuro;
	}

	public void setBuyingPriceEuro(BigDecimal buyingPrEuro) {
		this.buyingPriceEuro = buyingPrEuro;
	}

	public BigDecimal getOrderFactor() {
		return orderFactor;
	}

	public void setOrderFactor(BigDecimal ordFactor) {
		this.orderFactor = ordFactor;
	}

	public String getMultiple() {
		return multiple;
	}

	public void setMultiple(String multi) {
		this.multiple = multi;
	}

	public BigDecimal getRoundedBuyingUnit() {
		return roundedBuyingUnit;
	}

	public void setRoundedBuyingUnit(BigDecimal roundedBU) {
		this.roundedBuyingUnit = roundedBU;
	}

	public BigDecimal getMRP() {
		return mrp;
	}

	public void setMRP(BigDecimal artMRP) {
		this.mrp = artMRP;
	}

	public BigDecimal getVAT() {
		return vat;
	}

	public void setVAT(BigDecimal artVAT) {
		this.vat = artVAT;
	}

}
