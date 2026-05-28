package net.metrosystems.ufm.common.webservice;

import java.util.List;

import javax.xml.bind.annotation.XmlRootElement;

@XmlRootElement(name="WHOrders")

public class WHOrders {

	List<Order> orders;

	public List<Order> getOrders() {
		return orders;
	}

	public void setOrders(List<Order> orders) {
		this.orders = orders;
	}

	
}
