package net.metrosystems.ufm.common.webservice.vto;

import java.util.List;

import javax.xml.bind.annotation.XmlRootElement;

@XmlRootElement(name="orderrequest")
public class OrderRequest {

	List<JsonOrder> orders;
	//List<OrderPositionResponseEnty> response;

	public List<JsonOrder> getOrders() {
		return orders;
	}

	public void setOrders(List<JsonOrder> orders) {
		this.orders = orders;
	}
}
