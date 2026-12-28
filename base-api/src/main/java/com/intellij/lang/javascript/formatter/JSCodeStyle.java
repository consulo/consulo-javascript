/*
 * Copyright 2013-2026 consulo.io
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package com.intellij.lang.javascript.formatter;

import consulo.annotation.access.RequiredReadAction;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.javascript.localize.JavaScriptLocalize;
import consulo.language.codeStyle.CodeStyle;
import consulo.language.codeStyle.CodeStyleSettings;
import consulo.language.codeStyle.property.CodeStyleProperty;
import consulo.language.codeStyle.property.CodeStylePropertyGroup;
import consulo.language.codeStyle.property.CodeStyleValues;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiFile;
import consulo.project.Project;

/**
 * The options of the code style only JavaScript has. All versions of the language share them.
 *
 * @author VISTALL
 * @since 2026-12-28
 */
public final class JSCodeStyle {
    public static final CodeStylePropertyGroup GROUP = CodeStylePropertyGroup.create("JSCodeStyleSettings");

    /**
     * The package statement of ActionScript.
     */
    public static final CodeStyleProperty<Boolean> INDENT_PACKAGE_CHILDREN = GROUP.bool("INDENT_PACKAGE_CHILDREN")
        .title(JavaScriptLocalize.codeStyleOptionIndentPackageChildren())
        .oldText("0", false)
        .oldText("1", true)
        .build();

    public static final CodeStyleProperty<Boolean> USE_SEMICOLON_AFTER_STATEMENT = GROUP.bool("USE_SEMICOLON_AFTER_STATEMENT")
        .title(JavaScriptLocalize.codeStyleOptionUseSemicolonAfterStatement())
        .defaultValue(true)
        .build();

    public static final CodeStyleProperty<String> FIELD_PREFIX = GROUP.string("FIELD_PREFIX")
        .title(JavaScriptLocalize.codeStyleOptionFieldPrefix())
        .section(JavaScriptLocalize.codeStyleSectionNaming())
        .defaultValue("_")
        .build();

    public static final CodeStyleProperty<String> PROPERTY_PREFIX = GROUP.string("PROPERTY_PREFIX")
        .title(JavaScriptLocalize.codeStyleOptionPropertyPrefix())
        .section(JavaScriptLocalize.codeStyleSectionNaming())
        .build();

    private JSCodeStyle() {
    }

    /**
     * @return the code style for the file of the element
     */
    @RequiredReadAction
    public static CodeStyleValues of(PsiElement element) {
        PsiFile file = element.getContainingFile();
        return file == null ? of(element.getProject()) : of(CodeStyle.getSettings(file));
    }

    /**
     * @return the code style of the project, for code which has no file yet
     */
    public static CodeStyleValues of(Project project) {
        return of(CodeStyle.getSettings(project));
    }

    public static CodeStyleValues of(CodeStyleSettings settings) {
        return settings.getValues(JavaScriptLanguage.INSTANCE);
    }
}
