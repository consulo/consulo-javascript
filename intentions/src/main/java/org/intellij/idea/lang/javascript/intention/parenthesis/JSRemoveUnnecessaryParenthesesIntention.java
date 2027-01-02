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
package org.intellij.idea.lang.javascript.intention.parenthesis;

import com.intellij.lang.javascript.psi.JSBinaryExpression;
import com.intellij.lang.javascript.psi.JSExpression;
import com.intellij.lang.javascript.psi.JSFunctionExpression;
import com.intellij.lang.javascript.psi.JSParenthesizedExpression;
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
import org.intellij.idea.lang.javascript.intention.JSIntention;
import org.intellij.idea.lang.javascript.psiutil.ErrorUtil;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;
import org.intellij.idea.lang.javascript.psiutil.ParenthesesUtils;

import java.util.List;

@ExtensionImpl
public class JSRemoveUnnecessaryParenthesesIntention extends JSIntention {
    @Override
    public String getId() {
        return "JSRemoveUnnecessaryParenthesesIntention";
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
        return JSIntentionLocalize.intentionJsRemoveUnnecessaryParenthesesDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsRemoveUnnecessaryParenthesesBefore(),
            JSIntentionLocalize.intentionJsRemoveUnnecessaryParenthesesAfter()
        ));
    }

    @Override
    public LocalizeValue getName() {
        return JSIntentionLocalize.parenthesisRemoveUnnecessaryParentheses();
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new UnnecessaryParenthesesPredicate();
    }

    @Override
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        JSExpression exp = (JSExpression)element;

        while (exp.getParent() instanceof JSExpression parentExp) {
            exp = parentExp;
        }

        String newExpression = ParenthesesUtils.removeParentheses(exp);

        JSElementFactory.replaceExpression(exp, newExpression);
    }

    private static class UnnecessaryParenthesesPredicate implements JSElementPredicate {
        @Override
        @RequiredReadAction
        public boolean satisfiedBy(PsiElement element) {
            if (element instanceof JSParenthesizedExpression expression && !ErrorUtil.containsError(element)) {
                if (!(expression.getParent() instanceof JSExpression parentExpression)) {
                    return true;
                }

                JSExpression body = expression.getInnerExpression();

                if (body instanceof JSParenthesizedExpression) {
                    return true;
                }

                int parentPrecendence = ParenthesesUtils.getPrecendence(parentExpression);
                int childPrecendence = ParenthesesUtils.getPrecendence(body);

                if (parentPrecendence > childPrecendence) {
                    return !(body instanceof JSFunctionExpression);
                }
                else if (parentPrecendence == childPrecendence
                    && parentExpression instanceof JSBinaryExpression parentBinaryExpression
                    && body instanceof JSBinaryExpression bodyBinaryExpression) {
                    IElementType parentOperator = parentBinaryExpression.getOperationSign();
                    IElementType childOperator = bodyBinaryExpression.getOperationSign();
                    JSExpression lhs = parentBinaryExpression.getLOperand();

                    return lhs.equals(expression) && parentOperator.equals(childOperator);
                }
            }
            return false;
        }
    }
}
