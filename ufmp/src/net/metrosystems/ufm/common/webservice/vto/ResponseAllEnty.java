package net.metrosystems.ufm.common.webservice.vto;
import java.util.List;

import javax.xml.bind.annotation.XmlRootElement;

@XmlRootElement(name="VTOOrders")
public class ResponseAllEnty{

List<ResponseEnty> positions;

public List<ResponseEnty> getOrders() {
		return positions;
	}

	public void setOrders(List<ResponseEnty> positions) {
		this.positions = positions;
	}

}