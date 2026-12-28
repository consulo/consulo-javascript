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
package consulo.javascript.it.codeStyle;

import com.intellij.lang.javascript.formatter.JSCodeStyle;
import consulo.application.ReadAction;
import consulo.application.WriteAction;
import consulo.application.internal.TransferredWriteActionService;
import consulo.it.AllowLogError;
import consulo.it.CodeInsightTestFixture;
import consulo.it.HeadlessProjectExtension;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.language.codeStyle.CodeStyleManager;
import consulo.language.codeStyle.CodeStyleSettings;
import consulo.language.codeStyle.CodeStyleSettingsManager;
import consulo.language.codeStyle.WrapType;
import consulo.language.codeStyle.internal.state.CodeStyleSchemeState;
import consulo.language.codeStyle.internal.state.CodeStyleXml;
import consulo.language.codeStyle.property.CodeStyleDescription;
import consulo.language.codeStyle.property.CodeStyleProperty;
import consulo.language.codeStyle.property.CodeStyleValues;
import consulo.language.codeStyle.property.StandardCodeStyle;
import consulo.language.psi.PsiDocumentManager;
import consulo.language.psi.PsiFile;
import consulo.project.Project;
import consulo.undoRedo.CommandProcessor;
import consulo.util.jdom.JDOMUtil;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

import java.io.StringReader;
import java.util.stream.Stream;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * The code style of JavaScript, from the saved state to the formatted text.
 *
 * @author VISTALL
 * @since 2026-12-28
 */
@ExtendWith(HeadlessProjectExtension.class)
public class JavaScriptCodeStyleTest {
    /**
     * As the versions before the properties have written it.
     */
    private static final String OLD_XML = """
        <value version="173">
          <JSCodeStyleSettings>
            <option name="INDENT_PACKAGE_CHILDREN" value="1" />
            <option name="USE_SEMICOLON_AFTER_STATEMENT" value="false" />
            <option name="FIELD_PREFIX" value="my" />
          </JSCodeStyleSettings>
          <codeStyleSettings language="JavaScript">
            <option name="KEEP_LINE_BREAKS" value="true" />
            <option name="METHOD_PARAMETERS_WRAP" value="2" />
          </codeStyleSettings>
        </value>
        """;

    private static int ourFileCount;

    @Test
    public void oldSettingsAreRead() throws Exception {
        CodeStyleSettings settings = new CodeStyleSettings();
        settings.loadState(CodeStyleXml.readScheme(JDOMUtil.load(new StringReader(OLD_XML))));
        CodeStyleValues values = settings.getValues(JavaScriptLanguage.INSTANCE);
        assertThat(values.get(JSCodeStyle.INDENT_PACKAGE_CHILDREN)).isTrue();
        assertThat(values.get(JSCodeStyle.USE_SEMICOLON_AFTER_STATEMENT)).isFalse();
        assertThat(values.get(JSCodeStyle.FIELD_PREFIX)).isEqualTo("my");
        assertThat(values.get(StandardCodeStyle.KEEP_LINE_BREAKS)).isTrue();
        assertThat(values.get(StandardCodeStyle.METHOD_PARAMETERS_WRAP)).isEqualTo(WrapType.ALWAYS);
        assertThat(values.get(StandardCodeStyle.INDENT_SIZE)).as("a default of the language").isEqualTo(2);

        CodeStyleSchemeState state = settings.getState();
        assertThat(state.xml).as("nothing is left as xml").isNull();
        CodeStyleSettings again = new CodeStyleSettings();
        again.loadState(state);
        assertThat(again).isEqualTo(settings);
    }

    @Test
    public void nothingIsWrittenForDefaults() {
        CodeStyleSchemeState state = new CodeStyleSettings().getState();
        assertThat(state.getGroup("JSCodeStyleSettings")).isNull();
        assertThat(state.getLanguage("JavaScript")).isNull();
    }

    /**
     * Options which are on the page, and what they do.
     */
    static Stream<Arguments> options() {
        return Stream.of(
            Arguments.of("METHOD_BRACE_STYLE", "next_line", """
                function move(a) {
                  return a << 1;
                }
                """, """
                function move(a)
                {
                  return a << 1;
                }
                """),
            Arguments.of("SPACE_AROUND_SHIFT_OPERATORS", "false", """
                function move(a) {
                  return a << 1;
                }
                """, """
                function move(a) {
                  return a<<1;
                }
                """),
            Arguments.of("SPACE_WITHIN_METHOD_CALL_PARENTHESES", "true", """
                call(a, call());
                """, """
                call( a, call() );
                """),
            Arguments.of("SPACE_AROUND_LOGICAL_OPERATORS", "false", """
                a = b ?? c;
                """, """
                a = b??c;
                """),
            Arguments.of("SPACE_BEFORE_CLASS_LBRACE", "false", """
                class A {
                }
                """, """
                class A{
                }
                """),
            Arguments.of("CLASS_BRACE_STYLE", "next_line", """
                class A {
                }
                """, """
                class A
                {
                }
                """),
            Arguments.of("METHOD_BRACE_STYLE", "whitesmiths", """
                var f = a => {
                  return a;
                };
                """, """
                var f = a => {
                  return a;
                };
                """),
            Arguments.of("SPACE_BEFORE_ELSE_KEYWORD", "false", """
                if (a) {
                  b();
                } else {
                  c();
                }
                """, """
                if (a) {
                  b();
                }else {
                  c();
                }
                """),
            Arguments.of("SPACE_BEFORE_WHILE_KEYWORD", "false", """
                do {
                  b();
                } while (a);
                """, """
                do {
                  b();
                }while (a);
                """),
            Arguments.of("METHOD_PARAMETERS_WRAP", "split_into_lines", """
                function move(a, b, c) {
                }
                """, """
                function move(a,
                              b,
                              c) {
                }
                """),
            Arguments.of("TERNARY_OPERATION_WRAP", "split_into_lines", """
                a = b ? c : d;
                """, """
                a = b ?
                    c :
                    d;
                """),
            Arguments.of("SPACE_AFTER_SEMICOLON", "false", """
                for (a = 0; a < 1; a++) {
                }
                """, """
                for (a = 0;a < 1;a++) {
                }
                """),
            Arguments.of("SPACE_AFTER_COMMA", "false", """
                for (a = 0, b = 1; a < b; a++) {
                }
                """, """
                for (a = 0,b = 1; a < b; a++) {
                }
                """),
            Arguments.of("CLASS_BRACE_STYLE", "next_line_if_wrapped", """
                class A // the spice
                {
                }
                """, """
                class A // the spice
                {
                }
                """),
            Arguments.of("METHOD_BRACE_STYLE", "next_line", """
                var a = {
                  foo() {
                    return 1;
                  }
                };
                """, """
                var a = {
                  foo()
                  {
                    return 1;
                  }
                };
                """),
            Arguments.of("METHOD_BRACE_STYLE", "whitesmiths", """
                var a = {
                  foo() {
                    return 1;
                  }
                };
                """, """
                var a = {
                  foo()
                    {
                    return 1;
                    }
                };
                """),
            Arguments.of("FOR_STATEMENT_WRAP", "split_into_lines", """
                for (var i = 0; i < n; i++) {
                }
                """, """
                for (var i = 0;
                     i < n;
                     i++) {
                }
                """),
            Arguments.of("METHOD_PARAMETERS_WRAP", "split_into_lines", """
                function move({b}, c) {
                }
                """, """
                function move({b},
                              c) {
                }
                """),
            Arguments.of("CLASS_BRACE_STYLE", "gnu", """
                class A {
                  foo() {
                  }
                }
                """, """
                class A
                  {
                    foo() {
                    }
                  }
                """)
        );
    }

    @ParameterizedTest(name = "{0}={1}")
    @MethodSource("options")
    // the injectors of literals and comments need modules which are not there in a test
    @AllowLogError("consulo.component.internal.NewExtensionPointImpl")
    public void optionIsUsed(String name, String value, String before, String after, CodeInsightTestFixture fixture) throws Exception {
        CodeStyleSettings settings = new CodeStyleSettings();
        assertThat(format(fixture, before, settings)).as("with the defaults").isEqualTo(before);

        CodeStyleProperty<?> property = StandardCodeStyle.GROUP.findProperty(name);
        if (property == null) {
            property = JSCodeStyle.GROUP.findProperty(name);
        }
        assertThat(property).as(name).isNotNull();
        assertThat(property.setFromText(settings.getValues(JavaScriptLanguage.INSTANCE), value)).as(value).isTrue();
        assertThat(isOnPage(property)).as("on a page").isTrue();
        assertThat(format(fixture, before, settings)).isEqualTo(after);
    }

    private static boolean isOnPage(CodeStyleProperty<?> property) {
        return CodeStyleDescription.forLanguage(JavaScriptLanguage.INSTANCE).getPages().stream()
            .flatMap(page -> page.getSections().stream())
            .flatMap(section -> section.getRows().stream())
            .anyMatch(row -> row.property() == property);
    }

    private static String format(CodeInsightTestFixture fixture, String text, CodeStyleSettings settings) throws Exception {
        Project project = fixture.getProject();
        PsiFile file = fixture.addFileToProject("src/f" + ourFileCount++ + "/Dune.js", text);
        CodeStyleSettingsManager manager = CodeStyleSettingsManager.getInstance(project);
        manager.setTemporarySettings(settings);
        try {
            WriteAction.run(() -> project.getApplication()
                .getInstance(TransferredWriteActionService.class)
                .runOnEdtWithTransferredWriteActionAndWait(() -> CommandProcessor.getInstance().newCommand().project(project)
                    .run(() -> CodeStyleManager.getInstance(project).reformatText(file, 0, file.getTextLength()))));
        }
        finally {
            manager.dropTemporarySettings();
        }
        return ReadAction.compute(() -> PsiDocumentManager.getInstance(project).getDocument(file).getText());
    }
}
