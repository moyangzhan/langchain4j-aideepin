package com.moyz.adi.common.util;

import com.moyz.adi.common.exception.BaseException;
import dev.langchain4j.data.image.Image;
import dev.langchain4j.data.message.Content;
import dev.langchain4j.data.message.ImageContent;
import dev.langchain4j.data.message.TextContent;
import dev.langchain4j.model.input.Prompt;
import org.apache.commons.lang3.StringUtils;

import java.lang.reflect.Method;
import java.lang.reflect.Parameter;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.regex.Matcher;
import java.util.stream.Collectors;
import java.util.stream.Stream;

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
