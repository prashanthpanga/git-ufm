package net.metrosystems.ufm.common.webservice.vto;

import java.util.List;

import javax.xml.bind.annotation.XmlRootElement;

@XmlRootElement(name="VTOOrders")
public class VTOOrders {
	List<VTOOrderEntity> orders;

	public List<VTOOrderEntity> getOrders() {
		return orders;
	}

	public void setOrders(List<VTOOrderEntity> orders) {
		this.orders = orders;
	}

}
