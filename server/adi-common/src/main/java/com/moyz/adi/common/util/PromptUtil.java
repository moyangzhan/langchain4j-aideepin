package com.moyz.adi.common.util;

import com.moyz.adi.common.exception.BaseException;
import org.apache.commons.lang3.StringUtils;

import java.util.Map;
import java.util.regex.Matcher;

import static com.moyz.adi.common.cosntant.AdiConstant.*;
import static com.moyz.adi.common.enums.ErrorEnum.A_USER_QUESTION_NOT_FOUND;

public class PromptUtil {

    public static String createPrompt(String question, String memory, String information, String extraInfo) {
        return createPrompt(question, memory, information, extraInfo, "zh-CN");
    }

    public static String createPrompt(String question, String memory, String information, String extraInfo, String locale) {
        if (StringUtils.isBlank(question)) {
            throw new BaseException(A_USER_QUESTION_NOT_FOUND);
        }
        if (StringUtils.isAllBlank(memory, information, extraInfo)) {
            return question;
        }
        var template = isZhLocale(locale) ? PROMPT_INFO_EXTRA_TEMPLATE : PROMPT_INFO_EXTRA_TEMPLATE_EN;
        return template.apply(Map.of("question", question, "memory", memory, "information", Matcher.quoteReplacement(information), "extraInfo", extraInfo)).text();
    }

    private static boolean isZhLocale(String locale) {
        return locale != null && locale.startsWith("zh");
    }
}
