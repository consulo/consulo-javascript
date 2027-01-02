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
package org.intellij.idea.lang.javascript.intention.constant;

import com.intellij.lang.javascript.psi.JSCallExpression;
import com.intellij.lang.javascript.psi.JSExpression;
import com.intellij.lang.javascript.psi.JSLiteralExpression;
import com.intellij.lang.javascript.psi.JSReferenceExpression;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.intention.localize.JSIntentionLocalize;
import consulo.javascript.language.JavaScriptFileType;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.language.Language;
import consulo.language.editor.intention.IntentionExample;
import consulo.language.psi.PsiElement;
import consulo.language.util.IncorrectOperationException;
import consulo.localize.LocalizeValue;
import consulo.util.lang.StringEscapeUtil;
import org.intellij.idea.lang.javascript.intention.JSElementPredicate;
import org.intellij.idea.lang.javascript.intention.JSIntention;
import org.intellij.idea.lang.javascript.psiutil.ErrorUtil;
import org.intellij.idea.lang.javascript.psiutil.ExpressionUtil;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;

import java.util.List;

@ExtensionImpl
public class JSConstantExpressionIntention extends JSIntention {
    @Override
    public String getId() {
        return "JSConstantExpressionIntention";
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
        return JSIntentionLocalize.intentionJsConstantExpressionDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsConstantExpressionBefore(),
            JSIntentionLocalize.intentionJsConstantExpressionAfter()
        ));
    }

    @Override
    public LocalizeValue getName() {
        return JSIntentionLocalize.constantComputeExpression();
    }

    @Override
    protected JSElementPredicate getElementPredicate() {
        return new ConstantExpressionPredicate();
    }

    @Override
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        JSExpression expression = (JSExpression) element;
        Object value = ExpressionUtil.computeConstantExpression(expression);
        String newExpression = value instanceof String strValue
            ? StringEscapeUtil.quote(strValue, '"')
            : String.valueOf(value);
        JSElementFactory.replaceExpression(expression, newExpression);
    }

    private static class ConstantExpressionPredicate implements JSElementPredicate {
        @Override
        public boolean satisfiedBy(PsiElement element) {
            return element instanceof JSExpression expression
                && !ErrorUtil.containsError(element)
                && !(element instanceof JSLiteralExpression)
                && !(element instanceof JSReferenceExpression refExpr && refExpr.getQualifier() != null)
                && !(expression instanceof JSCallExpression)
                && ExpressionUtil.isConstantExpression(expression)
                && ExpressionUtil.computeConstantExpression(expression) != null
                && !(element.getParent() instanceof JSExpression parentExpr && ExpressionUtil.isConstantExpression(parentExpr));
        }
    }
}
