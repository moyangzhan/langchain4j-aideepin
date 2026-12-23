package com.moyz.adi.common.searchengine;

import com.moyz.adi.common.cosntant.AdiConstant;
import com.moyz.adi.common.dto.SearchReturn;
import com.moyz.adi.common.util.LocalCache;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * With the Google search setting row missing or blank (e.g. degraded after an AES key
 * change), the searcher is constructed disabled instead of failing, and searches come
 * back empty.
 */
class GoogleSearchEngineServiceDegradedTest {

    @BeforeEach
    void setUp() {
        LocalCache.CONFIGS.clear();
    }

    @AfterEach
    void tearDown() {
        LocalCache.CONFIGS.clear();
    }

    @Test
    void constructionSurvivesAMissingSettingRow() {
        GoogleSearchEngineService service = assertDoesNotThrow(() -> new GoogleSearchEngineService(null));

        assertFalse(service.isEnabled());
    }

    @Test
    void constructionSurvivesABlankSettingRow() {
        LocalCache.CONFIGS.put(AdiConstant.SysConfigKey.GOOGLE_SETTING, "");

        GoogleSearchEngineService service = new GoogleSearchEngineService(null);

        assertFalse(service.isEnabled());
        SearchReturn result = service.search("query", "cn", "zh-cn", 3);
        assertTrue(result.getItems().isEmpty());
    }
}
