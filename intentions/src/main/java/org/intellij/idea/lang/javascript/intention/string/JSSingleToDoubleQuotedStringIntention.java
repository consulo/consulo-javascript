/*
 * Copyright 2005-2006 Olivier Descout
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
package org.intellij.idea.lang.javascript.intention.string;

import com.intellij.lang.javascript.psi.JSLiteralExpression;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.intention.localize.JSIntentionLocalize;
import consulo.javascript.language.JavaScriptFileType;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.language.Language;
import consulo.language.editor.intention.IntentionExample;
import consulo.language.psi.PsiElement;
import consulo.language.util.IncorrectOperationException;
import consulo.localize.LocalizeValue;
import org.intellij.idea.lang.javascript.intention.JSElementPredicate;
import org.intellij.idea.lang.javascript.intention.JSIntention;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;

import java.util.List;

@ExtensionImpl
public class JSSingleToDoubleQuotedStringIntention extends JSIntention {
    @Override
    public String getId() {
        return "JSSingleToDoubleQuotedStringIntention";
    }

    @Override
    public Language getLanguage() {
        return JavaScriptLanguage.INSTANCE;
    }

    @Override
    public LocalizeValue[] getGroupPath() {
        return new LocalizeValue[]{JSIntentionLocalize.intentionGroupOther()};
    }

    @Override
    public LocalizeValue getDescription() {
        return JSIntentionLocalize.intentionJsSingleToDoubleQuotedStringDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsSingleToDoubleQuotedStringBefore(),
            JSIntentionLocalize.intentionJsSingleToDoubleQuotedStringAfter()
        ));
    }

    @Override
    public LocalizeValue getName() {
        return JSIntentionLocalize.stringSingleToDoubleQuotedString();
    }

    @Override
    protected JSElementPredicate getElementPredicate() {
        return new SingleToDoubleQuotedStringPredicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        JSLiteralExpression charLiteral = (JSLiteralExpression)element;

        JSElementFactory.replaceExpression(charLiteral, changeQuotes(charLiteral.getText()));
    }

    static String changeQuotes(String charLiteral) {
        StringBuilder buffer = new StringBuilder(charLiteral);
        int simpleIndex = charLiteral.lastIndexOf(StringUtil.SIMPLE_QUOTE, charLiteral.length() - 2);
        int doubleIndex = charLiteral.lastIndexOf(StringUtil.DOUBLE_QUOTE);

        while (simpleIndex > 0 || doubleIndex >= 0) {
            if (simpleIndex > doubleIndex) {
                if (charLiteral.charAt(simpleIndex - 1) == StringUtil.BACKSLASH) {
                    buffer.deleteCharAt(simpleIndex - 1);
                }
                simpleIndex = charLiteral.lastIndexOf(StringUtil.SIMPLE_QUOTE, simpleIndex - 2);
            }
            else {
                if (charLiteral.charAt(doubleIndex - 1) != StringUtil.BACKSLASH) {
                    buffer.insert(doubleIndex, StringUtil.BACKSLASH);
                }
                doubleIndex = charLiteral.lastIndexOf(StringUtil.DOUBLE_QUOTE, doubleIndex - 1);
            }
        }
        buffer.setCharAt(0, StringUtil.DOUBLE_QUOTE);
        buffer.setCharAt(buffer.length() - 1, StringUtil.DOUBLE_QUOTE);

        return buffer.toString();
    }

    private static class SingleToDoubleQuotedStringPredicate implements JSElementPredicate {
        @Override
        public boolean satisfiedBy(PsiElement element) {
            return element instanceof JSLiteralExpression expression && StringUtil.isSimpleQuoteStringLiteral(expression);
        }
    }
}
