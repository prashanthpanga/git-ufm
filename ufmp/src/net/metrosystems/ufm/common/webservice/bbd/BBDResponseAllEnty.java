package net.metrosystems.ufm.common.webservice.bbd;
import java.util.List;

import javax.xml.bind.annotation.XmlRootElement;

@XmlRootElement(name="BBDOrder")

public class BBDResponseAllEnty {

	List<BBDResponseEntity> items;

	public List<BBDResponseEntity> getItems() {
		return items;
	}

	public void setItems(List<BBDResponseEntity> items) {
		this.items = items;
	}

}
