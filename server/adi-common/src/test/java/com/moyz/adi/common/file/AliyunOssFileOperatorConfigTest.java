package com.moyz.adi.common.file;

import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.mock.web.MockMultipartFile;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * With OSS selected as the storage location and OSS unavailable (not configured or misconfigured),
 * each storage operation reports the dedicated OSS-unavailable prompt.
 */
class AliyunOssFileOperatorConfigTest {

    private AliyunOssFileOperator operator;
    private AliyunOssFileHelper helper;

    @BeforeEach
    void setUp() {
        operator = new AliyunOssFileOperator();
        helper = mock(AliyunOssFileHelper.class);
        when(helper.isAvailable()).thenReturn(false);
        AliyunOssFileOperator.init(helper);
    }

    @AfterEach
    void tearDown() {
        AliyunOssFileOperator.init(null);
    }

    @Test
    void saveReportsOssConfigEmpty() {
        MockMultipartFile file = new MockMultipartFile("file", "a.png", "image/png", new byte[]{1});

        BaseException error = assertThrows(BaseException.class, () -> operator.save(file, true, "a"));

        assertEquals(ErrorEnum.C_OSS_UNAVAILABLE.getCode(), error.getCode());
    }

    @Test
    void getUrlReportsOssConfigEmpty() {
        com.moyz.adi.common.entity.AdiFile adiFile = new com.moyz.adi.common.entity.AdiFile();
        adiFile.setUuid("u1");
        adiFile.setExt("png");

        BaseException error = assertThrows(BaseException.class, () -> operator.getFileUrl(adiFile));

        assertEquals(ErrorEnum.C_OSS_UNAVAILABLE.getCode(), error.getCode());
    }

    @Test
    void checkIfExistReportsOssConfigEmpty() {
        com.moyz.adi.common.entity.AdiFile adiFile = new com.moyz.adi.common.entity.AdiFile();
        adiFile.setUuid("u1");
        adiFile.setExt("png");

        BaseException error = assertThrows(BaseException.class, () -> operator.checkIfExist(adiFile));

        assertEquals(ErrorEnum.C_OSS_UNAVAILABLE.getCode(), error.getCode());
    }

    @Test
    void deleteReportsOssConfigEmpty() {
        com.moyz.adi.common.entity.AdiFile adiFile = new com.moyz.adi.common.entity.AdiFile();
        adiFile.setPath("u1.png");

        BaseException error = assertThrows(BaseException.class, () -> operator.delete(adiFile));

        assertEquals(ErrorEnum.C_OSS_UNAVAILABLE.getCode(), error.getCode());
    }
}
