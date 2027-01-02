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

import com.intellij.lang.javascript.JSTokenTypes;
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
import org.intellij.idea.lang.javascript.psiutil.BinaryOperatorUtils;
import org.intellij.idea.lang.javascript.psiutil.BoolUtils;
import org.intellij.idea.lang.javascript.psiutil.ErrorUtil;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;

import java.util.List;

@ExtensionImpl
public class JSRemoveBooleanEqualityIntention extends JSMutablyNamedIntention {
    @Override
    public String getId() {
        return "JSRemoveBooleanEqualityIntention";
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
        return JSIntentionLocalize.intentionJsRemoveBooleanEqualityDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsRemoveBooleanEqualityBefore(),
            JSIntentionLocalize.intentionJsRemoveBooleanEqualityAfter()
        ));
    }

    @Override
    protected LocalizeValue getBasicText() {
        return JSIntentionLocalize.boolRemoveBooleanEquality();
    }

    @Override
    @RequiredReadAction
    protected LocalizeValue getTextForElement(PsiElement element) {
        JSBinaryExpression binaryExpression = (JSBinaryExpression)element;

        return JSIntentionLocalize.boolRemoveBooleanEqualityMessage(
            BinaryOperatorUtils.getOperatorText(binaryExpression.getOperationSign())
        );
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new BooleanLiteralEqualityPredicate();
    }

    @Override
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        JSBinaryExpression exp = (JSBinaryExpression)element;
        boolean isEquals = exp.getOperationSign().equals(JSTokenTypes.EQEQ);
        JSExpression lhs = exp.getLOperand();
        JSExpression rhs = exp.getROperand();

        assert (lhs != null);
        assert (rhs != null);

        String lhsText = lhs.getText();
        String rhsText = rhs.getText();

        if (BoolUtils.TRUE.equals(lhsText)) {
            if (isEquals) {
                JSElementFactory.replaceExpression(exp, rhsText);
            }
            else {
                JSElementFactory.replaceExpressionWithNegatedExpression(rhs, exp);
            }
        }
        else if (BoolUtils.FALSE.equals(lhsText)) {
            if (isEquals) {
                JSElementFactory.replaceExpressionWithNegatedExpression(rhs, exp);
            }
            else {
                JSElementFactory.replaceExpression(exp, rhsText);
            }
        }
        else if (BoolUtils.TRUE.equals(rhsText)) {
            if (isEquals) {
                JSElementFactory.replaceExpression(exp, lhsText);
            }
            else {
                JSElementFactory.replaceExpressionWithNegatedExpression(lhs, exp);
            }
        }
        else {
            if (isEquals) {
                JSElementFactory.replaceExpressionWithNegatedExpression(lhs, exp);
            }
            else {
                JSElementFactory.replaceExpression(exp, lhsText);
            }
        }
    }

    private static class BooleanLiteralEqualityPredicate implements JSElementPredicate {
        @Override
        public boolean satisfiedBy(PsiElement element) {
            if (!(element instanceof JSBinaryExpression) || ErrorUtil.containsError(element)) {
                return false;
            }

            JSBinaryExpression expression = (JSBinaryExpression)element;
            IElementType sign = expression.getOperationSign();

            if (!(JSTokenTypes.EQEQ.equals(sign) || JSTokenTypes.NE.equals(sign))) {
                return false;
            }

            JSExpression lhs = expression.getLOperand();
            JSExpression rhs = expression.getROperand();

            return lhs != null && rhs != null && (BoolUtils.isBooleanLiteral(lhs) || BoolUtils.isBooleanLiteral(rhs));
        }
    }
}
