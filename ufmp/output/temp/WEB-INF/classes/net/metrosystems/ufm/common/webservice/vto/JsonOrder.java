package net.metrosystems.ufm.common.webservice.vto;

public class JsonOrder {

	private Long orderNumber;
	private int artNumber;
	private int var;
	private int bundle;
	private int supplier;
	public JsonOrder() {
		super();
		// TODO Auto-generated constructor stub
	}
	public JsonOrder(Long orderNumber, int artNumber, int var, int bundle,
			int supplier) {
		super();
		this.orderNumber = orderNumber;
		this.artNumber = artNumber;
		this.var = var;
		this.bundle = bundle;
		this.supplier = supplier;
	}
	public Long getOrderNumber() {
		return orderNumber;
	}
	public void setOrderNumber(Long orderNumber) {
		this.orderNumber = orderNumber;
	}
	public int getArtNumber() {
		return artNumber;
	}
	public void setArtNumber(int artNumber) {
		this.artNumber = artNumber;
	}
	public int getVar() {
		return var;
	}
	public void setVar(int var) {
		this.var = var;
	}
	public int getBundle() {
		return bundle;
	}
	public void setBundle(int bundle) {
		this.bundle = bundle;
	}
	public int getSupplier() {
		return supplier;
	}
	public void setSupplier(int supplier) {
		this.supplier = supplier;
	}
//	@Override
//	public String toString() {
//		return "JsonOrder [orderNumber=" + orderNumber + ", artNumber="
//				+ artNumber + ", varinat=" + variant + ", bundle=" + bundle
//				+ ", supplier=" + supplier + "]";
//	}
	
	
}
