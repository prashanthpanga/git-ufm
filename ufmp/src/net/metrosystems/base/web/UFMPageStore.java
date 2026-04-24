package net.metrosystems.base.web;

import net.metrosystems.ufm.supplierassignment.SAScreen;

import org.apache.wicket.page.IManageablePage;
import org.apache.wicket.pageStore.DefaultPageStore;
import org.apache.wicket.pageStore.IDataStore;
import org.apache.wicket.serialize.ISerializer;
import net.metrosystems.ufm.vkpricemaintenance.VKPMScreen;
import net.metrosystems.ufm.preorderstore.PreOrderStoreScreen;

public class UFMPageStore extends DefaultPageStore {
	public UFMPageStore(final ISerializer pageSerializer,
			final IDataStore dataStore, final int cacheSize) {
		super(pageSerializer, dataStore, cacheSize);
	}

	@Override
	public void storePage(String sessionId, IManageablePage page) {
		if (!(page instanceof SAScreen || page instanceof VKPMScreen || page instanceof PreOrderStoreScreen)) {
			super.storePage(sessionId, page);
		}
	}

}
