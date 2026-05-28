package net.metrosystems.ufm.common.webservice.vto;

public class DelDateOrder {

	private Long orderNumber;
	private int artNumber;
	private int var;
	private int bundle;
	private String deliveryDate;

	public DelDateOrder(Long orderNumber, int artNumber, int var, int bundle,
			String deliveryDate) {
		super();
		this.orderNumber = orderNumber;
		this.artNumber = artNumber;
		this.var = var;
		this.bundle = bundle;
		this.deliveryDate = deliveryDate;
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

	public String getDeliveryDate() {
		return deliveryDate;
	}

	public void setDeliveryDate(String deliveryDate) {
		this.deliveryDate = deliveryDate;
	}

	public DelDateOrder() {
		// TODO Auto-generated constructor stub
	}

}
