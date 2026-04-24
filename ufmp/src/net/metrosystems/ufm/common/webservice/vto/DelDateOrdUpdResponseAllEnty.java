package net.metrosystems.ufm.common.webservice.vto;

import java.util.List;
import javax.xml.bind.annotation.XmlRootElement;

@XmlRootElement(name="VTOOrders")
public class DelDateOrdUpdResponseAllEnty {

	List<DelDateOrdUpdResponseEnty> positions;

	public List<DelDateOrdUpdResponseEnty> getOrders() {
		return positions;
	}

	public void setOrders(List<DelDateOrdUpdResponseEnty> positions) {
		this.positions = positions;
	}
}
