package com.moyz.adi.chat.controller;

import com.moyz.adi.common.entity.ModelPlatform;
import com.moyz.adi.common.security.credential.CredentialCipher;
import com.moyz.adi.common.service.ModelPlatformService;
import com.moyz.adi.common.util.AesUtil;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;

import java.util.List;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.request.MockMvcRequestBuilders.get;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * The public platform listing never carries credentials:
 * the api key is cleared in the response body,
 * and the removed secret_key column no longer appears at all.
 */
class ModelControllerTest {

    private static final String AES_KEY = "0123456789abcdef";

    private MockMvc mockMvc;
    private ModelPlatformService modelPlatformService;
    private String previousAesKey;

    @BeforeEach
    void setUp() {
        previousAesKey = AesUtil.AES_KEY;
        AesUtil.AES_KEY = AES_KEY;
        ModelController controller = new ModelController();
        modelPlatformService = mock(ModelPlatformService.class);
        ReflectionTestUtils.setField(controller, "modelPlatformService", modelPlatformService);
        mockMvc = MockMvcBuilders.standaloneSetup(controller).build();
    }

    @AfterEach
    void tearDown() {
        AesUtil.AES_KEY = previousAesKey;
    }

    @Test
    void platformListingCarriesNoCredentials() throws Exception {
        ModelPlatform platform = new ModelPlatform();
        platform.setId(1L);
        platform.setName("openai");
        platform.setApiKey(CredentialCipher.encryptIfNeeded("sk-live-key"));
        when(modelPlatformService.listAll()).thenReturn(List.of(platform));

        mockMvc.perform(get("/model/platforms"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$[0].apiKey").value(""))
                .andExpect(jsonPath("$[0].secretKey").doesNotExist());
    }
}
