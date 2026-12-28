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
package consulo.javascript.impl.formatter;

import com.intellij.lang.javascript.formatter.JSCodeStyle;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.language.JavaScriptFileType;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.javascript.localize.JavaScriptLocalize;
import consulo.language.Language;
import consulo.language.codeStyle.property.CodeStyleDescription;
import consulo.language.codeStyle.property.LanguageCodeStyleProvider;
import consulo.language.codeStyle.property.StandardCodeStyle;
import consulo.language.codeStyle.property.StandardCodeStylePages;
import consulo.language.codeStyle.property.StandardIndents;

/**
 * @author VISTALL
 * @since 2026-12-28
 */
@ExtensionImpl
public class JavaScriptCodeStyleProvider implements LanguageCodeStyleProvider {
    @Override
    public Language getLanguage() {
        return JavaScriptLanguage.INSTANCE;
    }

    @Override
    public void describe(CodeStyleDescription description) {
        description.group(JSCodeStyle.GROUP);
        description.defaults()
            .set(StandardCodeStyle.INDENT_SIZE, 2)
            .set(StandardCodeStyle.CONTINUATION_INDENT_SIZE, 4)
            .set(StandardCodeStyle.TAB_SIZE, 2)
            .set(StandardCodeStyle.KEEP_LINE_BREAKS, false)
            .set(StandardCodeStyle.ALIGN_MULTILINE_BINARY_OPERATION, true)
            .set(StandardCodeStyle.ALIGN_MULTILINE_ASSIGNMENT, true)
            .set(StandardCodeStyle.ALIGN_MULTILINE_TERNARY_OPERATION, true);

        description.indents(StandardIndents.SMART).add(JSCodeStyle.INDENT_PACKAGE_CHILDREN);
        description.page(StandardCodeStylePages.INDENTS).sample(JavaScriptLocalize.codestyleSample(), JavaScriptFileType.INSTANCE);

        describeSpaces(description);
        describeBlankLines(description);
        describeWrapping(description);

        description.page(StandardCodeStylePages.CODE_GENERATION)
            .add(
                JSCodeStyle.USE_SEMICOLON_AFTER_STATEMENT,
                JSCodeStyle.FIELD_PREFIX,
                JSCodeStyle.PROPERTY_PREFIX,
                StandardCodeStyle.LINE_COMMENT_AT_FIRST_COLUMN,
                StandardCodeStyle.LINE_COMMENT_ADD_SPACE,
                StandardCodeStyle.BLOCK_COMMENT_AT_FIRST_COLUMN
            );
    }

    private static void describeSpaces(CodeStyleDescription description) {
        description.page(StandardCodeStylePages.SPACES)
            .sample(JavaScriptLocalize.codestyleSample(), JavaScriptFileType.INSTANCE)
            .add(
                StandardCodeStyle.SPACE_BEFORE_METHOD_PARENTHESES,
                StandardCodeStyle.SPACE_BEFORE_METHOD_CALL_PARENTHESES,
                StandardCodeStyle.SPACE_BEFORE_IF_PARENTHESES,
                StandardCodeStyle.SPACE_BEFORE_FOR_PARENTHESES,
                StandardCodeStyle.SPACE_BEFORE_WHILE_PARENTHESES,
                StandardCodeStyle.SPACE_BEFORE_SWITCH_PARENTHESES,
                StandardCodeStyle.SPACE_BEFORE_CATCH_PARENTHESES,
                StandardCodeStyle.SPACE_AROUND_ASSIGNMENT_OPERATORS,
                StandardCodeStyle.SPACE_AROUND_LOGICAL_OPERATORS,
                StandardCodeStyle.SPACE_AROUND_EQUALITY_OPERATORS,
                StandardCodeStyle.SPACE_AROUND_RELATIONAL_OPERATORS,
                StandardCodeStyle.SPACE_AROUND_BITWISE_OPERATORS,
                StandardCodeStyle.SPACE_AROUND_ADDITIVE_OPERATORS,
                StandardCodeStyle.SPACE_AROUND_MULTIPLICATIVE_OPERATORS,
                StandardCodeStyle.SPACE_AROUND_SHIFT_OPERATORS,
                StandardCodeStyle.SPACE_BEFORE_CLASS_LBRACE,
                StandardCodeStyle.SPACE_BEFORE_METHOD_LBRACE,
                StandardCodeStyle.SPACE_BEFORE_IF_LBRACE,
                StandardCodeStyle.SPACE_BEFORE_ELSE_LBRACE,
                StandardCodeStyle.SPACE_BEFORE_FOR_LBRACE,
                StandardCodeStyle.SPACE_BEFORE_WHILE_LBRACE,
                StandardCodeStyle.SPACE_BEFORE_DO_LBRACE,
                StandardCodeStyle.SPACE_BEFORE_SWITCH_LBRACE,
                StandardCodeStyle.SPACE_BEFORE_TRY_LBRACE,
                StandardCodeStyle.SPACE_BEFORE_CATCH_LBRACE,
                StandardCodeStyle.SPACE_BEFORE_FINALLY_LBRACE,
                StandardCodeStyle.SPACE_BEFORE_ELSE_KEYWORD,
                StandardCodeStyle.SPACE_BEFORE_WHILE_KEYWORD,
                StandardCodeStyle.SPACE_BEFORE_CATCH_KEYWORD,
                StandardCodeStyle.SPACE_BEFORE_FINALLY_KEYWORD,
                StandardCodeStyle.SPACE_WITHIN_METHOD_PARENTHESES,
                StandardCodeStyle.SPACE_WITHIN_METHOD_CALL_PARENTHESES,
                StandardCodeStyle.SPACE_WITHIN_IF_PARENTHESES,
                StandardCodeStyle.SPACE_WITHIN_FOR_PARENTHESES,
                StandardCodeStyle.SPACE_WITHIN_WHILE_PARENTHESES,
                StandardCodeStyle.SPACE_WITHIN_SWITCH_PARENTHESES,
                StandardCodeStyle.SPACE_WITHIN_CATCH_PARENTHESES,
                StandardCodeStyle.SPACE_BEFORE_QUEST,
                StandardCodeStyle.SPACE_AFTER_QUEST,
                StandardCodeStyle.SPACE_BEFORE_COLON,
                StandardCodeStyle.SPACE_AFTER_COLON,
                StandardCodeStyle.SPACE_BEFORE_COMMA,
                StandardCodeStyle.SPACE_AFTER_COMMA,
                StandardCodeStyle.SPACE_BEFORE_SEMICOLON,
                StandardCodeStyle.SPACE_AFTER_SEMICOLON
            );
    }

    private static void describeBlankLines(CodeStyleDescription description) {
        description.page(StandardCodeStylePages.BLANK_LINES)
            .sample(JavaScriptLocalize.codestyleSample(), JavaScriptFileType.INSTANCE)
            .add(
                StandardCodeStyle.KEEP_BLANK_LINES_IN_CODE,
                StandardCodeStyle.BLANK_LINES_AROUND_METHOD
            );
    }

    private static void describeWrapping(CodeStyleDescription description) {
        description.page(StandardCodeStylePages.WRAPPING)
            .sample(JavaScriptLocalize.codestyleSample(), JavaScriptFileType.INSTANCE)
            .sampleRightMargin(60)
            .add(
                StandardCodeStyle.RIGHT_MARGIN,
                StandardCodeStyle.VISUAL_GUIDES,
                StandardCodeStyle.WRAP_ON_TYPING,
                StandardCodeStyle.WRAP_LONG_LINES,
                StandardCodeStyle.KEEP_LINE_BREAKS,
                StandardCodeStyle.KEEP_FIRST_COLUMN_COMMENT,
                StandardCodeStyle.KEEP_SIMPLE_BLOCKS_IN_ONE_LINE,
                StandardCodeStyle.KEEP_SIMPLE_METHODS_IN_ONE_LINE,
                StandardCodeStyle.CLASS_BRACE_STYLE,
                StandardCodeStyle.METHOD_BRACE_STYLE,
                StandardCodeStyle.BRACE_STYLE,
                StandardCodeStyle.METHOD_PARAMETERS_WRAP,
                StandardCodeStyle.ALIGN_MULTILINE_PARAMETERS,
                StandardCodeStyle.ELSE_ON_NEW_LINE,
                StandardCodeStyle.FOR_STATEMENT_WRAP,
                StandardCodeStyle.ALIGN_MULTILINE_FOR,
                StandardCodeStyle.WHILE_ON_NEW_LINE,
                StandardCodeStyle.INDENT_CASE_FROM_SWITCH,
                StandardCodeStyle.CATCH_ON_NEW_LINE,
                StandardCodeStyle.FINALLY_ON_NEW_LINE,
                StandardCodeStyle.BINARY_OPERATION_WRAP,
                StandardCodeStyle.ALIGN_MULTILINE_BINARY_OPERATION,
                StandardCodeStyle.BINARY_OPERATION_SIGN_ON_NEXT_LINE,
                StandardCodeStyle.ASSIGNMENT_WRAP,
                StandardCodeStyle.ALIGN_MULTILINE_ASSIGNMENT,
                StandardCodeStyle.PLACE_ASSIGNMENT_SIGN_ON_NEXT_LINE,
                StandardCodeStyle.TERNARY_OPERATION_WRAP,
                StandardCodeStyle.ALIGN_MULTILINE_TERNARY_OPERATION,
                StandardCodeStyle.TERNARY_OPERATION_SIGNS_ON_NEXT_LINE
            );
    }
}
