package com.moyz.adi.common.validator;

import com.moyz.adi.common.dto.AskReq;
import com.moyz.adi.common.util.UuidUtil;
import jakarta.validation.ConstraintValidatorContext;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.RETURNS_DEEP_STUBS;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verifyNoInteractions;

/**
 * 钉住「UuidUtil 产出的 uuid 必须能通过请求校验」这条契约。角色 uuid 全部由 createShort() 生成
 * （CharacterService 的新建与注册默认角色两处），而 CharacterController.ask 入口带 @Validated：
 * 校验规则一旦与生成规则脱节，这些对话就发不出消息。2026-11-20 切到 v7 之后、11-25 修复之前，
 * 主干上就是这样。
 * <p>
 * 存量数据里是 v4 形态，所以 v4 也必须继续被接受，防止将来把规则收紧成只认 v7。
 * </p>
 */
class AskReqValidatorTest {

    private final ConstraintValidatorContext context = mock(ConstraintValidatorContext.class, RETURNS_DEEP_STUBS);
    private final AskReqValidator validator = new AskReqValidator();

    @Test
    void acceptsUuidProducedByUuidUtil() {
        assertTrue(validator.isValid(req(UuidUtil.createShort(), "hi"), context));
        verifyNoInteractions(context);
    }

    @ParameterizedTest
    @ValueSource(strings = {
            "f5660049284f41a7b301fd24176a711c", // v4：存量数据
            "0193a0b0c0d070f0a0b0c0d0e0f0a0b0", // v7
            "F5660049284F41A7B301FD24176A711C"  // 大写
    })
    void acceptsAny32HexRegardlessOfVersion(String characterUuid) {
        assertTrue(validator.isValid(req(characterUuid, "hi"), context));
    }

    @ParameterizedTest
    @ValueSource(strings = {"", "f5660049-284f-41a7-b301-fd24176a711c", "f5660049284f41a7b301fd24176a711"})
    void rejectsUuidThatIsNot32Hex(String characterUuid) {
        assertFalse(validator.isValid(req(characterUuid, "hi"), context));
    }

    @Test
    void rejectsRequestWithoutAnyInput() {
        assertFalse(validator.isValid(req(UuidUtil.createShort(), " "), context));
    }

    private static AskReq req(String characterUuid, String prompt) {
        AskReq req = new AskReq();
        req.setCharacterUuid(characterUuid);
        req.setPrompt(prompt);
        return req;
    }
}
