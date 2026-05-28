package net.metrosystems.ufm.common.webservice.bbd;
public class BBDOrderInfoJson {

	private String artNumber;
	private int packageType;
	private String sourceWarehouse;
	private String expiration;
	private Long quantity;
	public BBDOrderInfoJson() {
		super();
		// TODO Auto-generated constructor stub
	}
	public BBDOrderInfoJson(String artNumber, int packageType, String sourceWarehouse, String expiration,
			Long quantity) {
		super();
		this.artNumber = artNumber;
		this.packageType = packageType;
		this.sourceWarehouse = sourceWarehouse;
		this.expiration = expiration;
		this.quantity = quantity;
	}
	
	public String getArtNumber() {
		return artNumber;
	}
	public void setArtNumber(String artNumber) {
		this.artNumber = artNumber;
	}
	public int getPackageType() {
		return packageType;
	}
	public void setPackageType(int packageType) {
		this.packageType = packageType;
	}
	public String getSourceWarehouse() {
		return sourceWarehouse;
	}
	public void setSourceWarehouse(String sourceWarehouse) {
		this.sourceWarehouse = sourceWarehouse;
	}
	public String getExpiration() {
		return expiration;
	}
	public void setexpiration(String expiration) {
		this.expiration = expiration;
	}
	public Long getQuantity() {
		return quantity;
	}
	public void setQuantity(Long quantity) {
		this.quantity = quantity;
	}
	//	@Override
//	public String toString() {
//		return "JsonOrder [orderNumber=" + orderNumber + ", artNumber="
//				+ artNumber + ", varinat=" + variant + ", bundle=" + bundle
//				+ ", supplier=" + supplier + "]";
//	}
	
	
}