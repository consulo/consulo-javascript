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
package org.intellij.idea.lang.javascript.intention.bool;

import com.intellij.lang.javascript.psi.JSBinaryExpression;
import com.intellij.lang.javascript.psi.JSExpression;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.intention.localize.JSIntentionLocalize;
import consulo.javascript.language.JavaScriptFileType;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.language.Language;
import consulo.language.ast.IElementType;
import consulo.language.editor.intention.IntentionExample;
import consulo.language.psi.PsiElement;
import consulo.language.util.IncorrectOperationException;
import consulo.localize.LocalizeValue;
import org.intellij.idea.lang.javascript.intention.JSElementPredicate;
import org.intellij.idea.lang.javascript.intention.JSMutablyNamedIntention;
import org.intellij.idea.lang.javascript.psiutil.ComparisonUtils;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;

import java.util.List;

@ExtensionImpl
public class JSFlipComparisonIntention extends JSMutablyNamedIntention {
    @Override
    public String getId() {
        return "JSFlipComparisonIntention";
    }

    @Override
    public Language getLanguage() {
        return JavaScriptLanguage.INSTANCE;
    }

    @Override
    public LocalizeValue[] getGroupPath() {
        return new LocalizeValue[]{JSIntentionLocalize.intentionGroupBoolean()};
    }

    @Override
    public LocalizeValue getDescription() {
        return JSIntentionLocalize.intentionJsFlipComparisonDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsFlipComparisonBefore(),
            JSIntentionLocalize.intentionJsFlipComparisonAfter()
        ));
    }

    @Override
    protected LocalizeValue getBasicText() {
        return JSIntentionLocalize.boolFlipComparison();
    }

    @Override
    @RequiredReadAction
    public LocalizeValue getTextForElement(PsiElement element) {
        JSBinaryExpression exp = (JSBinaryExpression)element;
        String operatorText = null;
        String flippedOperatorText = null;

        if (exp != null) {
            operatorText = ComparisonUtils.getOperatorText(exp.getOperationSign());
            flippedOperatorText = ComparisonUtils.getFlippedOperatorText(exp.getOperationSign());
        }

        if (exp == null) {
            return JSIntentionLocalize.boolFlipComparisonUnknown();
        }
        else if (operatorText.equals(flippedOperatorText)) {
            return JSIntentionLocalize.boolFlipComparisonEquals(operatorText);
        }
        else {
            return JSIntentionLocalize.boolFlipComparisonNotEquals(operatorText, flippedOperatorText);
        }
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new ComparisonPredicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        JSBinaryExpression exp = (JSBinaryExpression)element;
        JSExpression lhs = exp.getLOperand();
        JSExpression rhs = exp.getROperand();
        IElementType sign = exp.getOperationSign();

        assert (rhs != null);

        String expString = rhs.getText() + ComparisonUtils.getFlippedOperatorText(sign) + lhs.getText();
        JSElementFactory.replaceExpression(exp, expString);
    }
}
