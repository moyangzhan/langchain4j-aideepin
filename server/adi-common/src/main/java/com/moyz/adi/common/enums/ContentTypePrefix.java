package com.moyz.adi.common.enums;

import lombok.AllArgsConstructor;
import lombok.Getter;

/**
 * Expected response content-type prefix for a model-platform output URL fetch.
 * Add a variant when a new consumer media type is introduced.
 */
@Getter
@AllArgsConstructor
public enum ContentTypePrefix {

    IMAGE("image/"),
    AUDIO("audio/");

    private final String value;
}
