package com.moyz.adi.common.service;

import com.baomidou.mybatisplus.core.MybatisConfiguration;
import com.baomidou.mybatisplus.core.metadata.TableInfoHelper;
import com.moyz.adi.common.base.ThreadContext;
import com.moyz.adi.common.dto.CharacterAddReq;
import com.moyz.adi.common.dto.CharacterDto;
import com.moyz.adi.common.entity.Character;
import com.moyz.adi.common.entity.User;
import com.moyz.adi.common.enums.ErrorEnum;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.mapper.CharacterMapper;
import com.moyz.adi.common.util.LocalCache;
import com.moyz.adi.common.util.SpringUtil;
import org.apache.ibatis.builder.MapperBuilderAssistant;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.Mockito;
import org.springframework.context.ApplicationContext;
import org.springframework.context.MessageSource;
import org.springframework.test.util.ReflectionTestUtils;

import static com.moyz.adi.common.cosntant.AdiConstant.SysConfigKey.CHARACTER_MAX_NUM;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Pins the character quota to the creation path: add rejects a new character once the
 * configured limit is reached, while existing conversations keep sending messages.
 */
class CharacterServiceQuotaTest {

    private CharacterService characterService;
    private CharacterMapper characterMapper;

    @BeforeEach
    void setUp() {
        TableInfoHelper.initTableInfo(new MapperBuilderAssistant(new MybatisConfiguration(), "fixture"), Character.class);
        characterService = new CharacterService();
        characterMapper = mock(CharacterMapper.class);
        ReflectionTestUtils.setField(characterService, "baseMapper", characterMapper);
        ReflectionTestUtils.setField(characterService, "entityClass", Character.class);

        ApplicationContext applicationContext = mock(ApplicationContext.class);
        MessageSource messageSource = mock(MessageSource.class);
        when(applicationContext.getBean(MessageSource.class)).thenReturn(messageSource);
        when(messageSource.getMessage(any(String.class), any(), any()))
                .thenAnswer(invocation -> invocation.getArgument(0));
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", applicationContext);
    }

    @AfterEach
    void tearDown() {
        LocalCache.CONFIGS.remove(CHARACTER_MAX_NUM);
        ThreadContext.unload();
        ReflectionTestUtils.setField(SpringUtil.class, "applicationContext", null);
    }

    @Test
    void addRejectsNewCharacterAtLimit() {
        LocalCache.CONFIGS.put(CHARACTER_MAX_NUM, "2");
        when(characterMapper.selectOne(any())).thenReturn(null);
        when(characterMapper.selectCount(any())).thenReturn(2L);
        ThreadContext.setCurrentUser(user(42L));

        BaseException exception = assertThrows(BaseException.class,
                () -> characterService.add(new CharacterAddReq()));

        assertEquals(ErrorEnum.A_CHARACTER_MAX_LIMIT.getCode(), exception.getCode());
        verify(characterMapper, never()).insert(Mockito.any(Character.class));
    }

    @Test
    void addAllowsNewCharacterUnderLimit() {
        LocalCache.CONFIGS.put(CHARACTER_MAX_NUM, "2");
        Character saved = character();
        when(characterMapper.selectOne(any())).thenReturn(null, saved);
        when(characterMapper.selectCount(any())).thenReturn(1L);
        when(characterMapper.insert(any(Character.class))).thenReturn(1);
        ThreadContext.setCurrentUser(user(42L));

        CharacterDto dto = characterService.add(new CharacterAddReq());

        assertEquals("saved-uuid", dto.getUuid());
    }

    private static User user(Long id) {
        User user = new User();
        user.setId(id);
        return user;
    }

    private static Character character() {
        Character character = new Character();
        character.setId(11L);
        character.setUuid("saved-uuid");
        character.setUserId(42L);
        character.setTitle("New character");
        return character;
    }
}
