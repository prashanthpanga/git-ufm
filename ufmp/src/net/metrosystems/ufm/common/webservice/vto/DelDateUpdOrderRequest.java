package net.metrosystems.ufm.common.webservice.vto;

import java.util.List;

import javax.xml.bind.annotation.XmlRootElement;

@XmlRootElement(name="deldateupdorderrequest")
public class DelDateUpdOrderRequest {
	
	public List<DelDateOrder> getOrders() {
		return orders;
	}

	public void setOrders(List<DelDateOrder> orders) {
		this.orders = orders;
	}

	List<DelDateOrder> orders;

}
