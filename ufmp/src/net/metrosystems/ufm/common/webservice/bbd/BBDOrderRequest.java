package net.metrosystems.ufm.common.webservice.bbd;
import java.util.List;

import javax.xml.bind.annotation.XmlRootElement;

@XmlRootElement(name="orderrequest")
public class BBDOrderRequest {

	List<BBDOrderInfoJson> items;

	public List<BBDOrderInfoJson> getItems() {
		return items;
	}

	public void setItems(List<BBDOrderInfoJson> items) {
		this.items = items;
	}
}
