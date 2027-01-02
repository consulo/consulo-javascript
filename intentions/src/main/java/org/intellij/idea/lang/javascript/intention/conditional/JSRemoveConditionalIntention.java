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
package org.intellij.idea.lang.javascript.intention.conditional;

import com.intellij.lang.javascript.psi.JSConditionalExpression;
import com.intellij.lang.javascript.psi.JSExpression;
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
import org.intellij.idea.lang.javascript.psiutil.BoolUtils;
import org.intellij.idea.lang.javascript.psiutil.ErrorUtil;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;
import org.intellij.idea.lang.javascript.psiutil.ParenthesesUtils;

import java.util.List;

@ExtensionImpl
public class JSRemoveConditionalIntention extends JSIntention {
    @Override
    public String getId() {
        return "JSRemoveConditionalIntention";
    }

    @Override
    public Language getLanguage() {
        return JavaScriptLanguage.INSTANCE;
    }

    @Override
    public LocalizeValue[] getGroupPath() {
        return new LocalizeValue[]{JSIntentionLocalize.intentionGroupConditional()};
    }

    @Override
    public LocalizeValue getDescription() {
        return JSIntentionLocalize.intentionJsRemoveConditionalDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsRemoveConditionalBefore(),
            JSIntentionLocalize.intentionJsRemoveConditionalAfter()
        ));
    }

    @Override
    public LocalizeValue getName() {
        return JSIntentionLocalize.conditionalRemoveConditional();
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new RemoveConditionalPredicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        JSConditionalExpression exp = (JSConditionalExpression)element;
        JSExpression condition = exp.getCondition();
        JSExpression thenExpression = exp.getThen();

        assert (thenExpression != null);

        String thenExpressionText = thenExpression.getText();
        String newExpression;

        newExpression = thenExpressionText.equals(BoolUtils.TRUE)
            ? condition.getText()
            : BoolUtils.getNegatedExpressionText(condition);
        JSElementFactory.replaceExpression(exp, newExpression);
    }

    private static class RemoveConditionalPredicate implements JSElementPredicate {
        @Override
        @RequiredReadAction
        public boolean satisfiedBy(PsiElement element) {
            if (element instanceof JSConditionalExpression condition && !ErrorUtil.containsError(element)) {
                JSExpression thenExpression = ParenthesesUtils.stripParentheses(condition.getThen());
                JSExpression elseExpression = ParenthesesUtils.stripParentheses(condition.getElse());

                if (condition.getCondition() == null || thenExpression == null || elseExpression == null) {
                    return false;
                }

                String thenText = thenExpression.getText();
                String elseText = elseExpression.getText();

                return (BoolUtils.TRUE.equals(elseText) && BoolUtils.FALSE.equals(thenText))
                    || (BoolUtils.TRUE.equals(thenText) && BoolUtils.FALSE.equals(elseText));
            }
            return false;
        }
    }
}
