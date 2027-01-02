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

import com.intellij.lang.javascript.psi.JSBinaryExpression;
import com.intellij.lang.javascript.psi.JSElement;
import com.intellij.lang.javascript.psi.JSExpression;
import com.intellij.lang.javascript.psi.impl.JSChangeUtil;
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
import consulo.util.lang.StringEscapeUtil;
import org.intellij.idea.lang.javascript.intention.JSElementPredicate;
import org.intellij.idea.lang.javascript.intention.JSMutablyNamedIntention;
import org.intellij.idea.lang.javascript.psiutil.BinaryOperatorUtils;
import org.intellij.idea.lang.javascript.psiutil.ExpressionUtil;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;
import org.intellij.idea.lang.javascript.psiutil.ParenthesesUtils;
import org.jspecify.annotations.Nullable;

import java.util.List;

@ExtensionImpl
public class JSConstantSubexpressionIntention extends JSMutablyNamedIntention {
    @Override
    public String getId() {
        return "JSConstantSubexpressionIntention";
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
        return JSIntentionLocalize.intentionJsConstantSubexpressionDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsConstantSubexpressionBefore(),
            JSIntentionLocalize.intentionJsConstantSubexpressionAfter()
        ));
    }

    @Override
    protected JSElementPredicate getElementPredicate() {
        return new ConstantSubexpressionPredicate();
    }

    @Override
    protected LocalizeValue getBasicText() {
        return JSIntentionLocalize.constantComputeSubexpression();
    }

    @Override
    @RequiredReadAction
    protected LocalizeValue getTextForElement(PsiElement element) {
        PsiElement parent = element.getParent();
        JSBinaryExpression binaryExpression = (JSBinaryExpression) (parent instanceof JSBinaryExpression ? parent : element);
        JSExpression lhs = binaryExpression.getLOperand();
        JSExpression leftSide = lhs instanceof JSBinaryExpression lhsBinaryExpression ? lhsBinaryExpression.getROperand() : lhs;
        IElementType operationSign = binaryExpression.getOperationSign();
        JSExpression rhs = binaryExpression.getROperand();

        assert rhs != null;
        assert leftSide != null;

        return JSIntentionLocalize.constantComputeSubexpressionMessage(
            leftSide.getText(),
            BinaryOperatorUtils.getOperatorText(operationSign),
            rhs.getText()
        );
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        PsiElement parent = element.getParent();
        JSExpression expression = (JSExpression) (parent instanceof JSBinaryExpression ? parent : element);
        StringBuilder newExpression = new StringBuilder();
        Object constantValue;

        if (expression instanceof JSBinaryExpression binaryExpression) {
            if (binaryExpression.getLOperand() instanceof JSBinaryExpression lhsBinaryExpr) {
                JSExpression rightSide = lhsBinaryExpr.getROperand();

                appendLeftSideText(lhsBinaryExpr, newExpression);

                assert rightSide != null;
            }
            constantValue = ExpressionUtil.computeConstantExpression(getSubexpression(binaryExpression));
        }
        else {
            constantValue = ExpressionUtil.computeConstantExpression(expression);
        }

        if (constantValue instanceof String strValue) {
            StringEscapeUtil.escape(strValue, '"', newExpression);
        }
        else {
            newExpression.append(constantValue);
        }
        JSElementFactory.replaceExpression(expression, newExpression.toString());
    }

    @RequiredReadAction
    private static void appendLeftSideText(JSBinaryExpression binaryExpression, StringBuilder builder) {
        builder.append(binaryExpression.getLOperand().getText())
            .append(BinaryOperatorUtils.getOperatorText(binaryExpression.getOperationSign()));
    }

    /**
     * Returns the smallest subexpression (if precedence allows it). For instance:
     * variable + 2 + 3 normally gets evaluated left to right -> (variable + 2)
     * + 3 this method returns the right most legal subexpression -> 2 + 3
     *
     * @param expression the expression to analyse
     * @return the found common sub-expression if found, or <tt>null</tt> otherwise.
     */
    @Nullable
    @RequiredReadAction
    private static JSBinaryExpression getSubexpression(JSBinaryExpression expression) {
        JSExpression rhs = expression.getROperand();
        IElementType sign = expression.getOperationSign();
        int parentPrecedence = ParenthesesUtils.getPrecendence(expression);

        if (rhs == null) {
            return null;
        }

        JSExpression lhs = expression.getLOperand();

        if (!(lhs instanceof JSBinaryExpression)) {
            return expression;
        }

        JSBinaryExpression lhsBinaryExpression = (JSBinaryExpression) lhs;
        int childPrecedence = ParenthesesUtils.getPrecendence(lhsBinaryExpression);
        JSExpression leftSide = lhsBinaryExpression.getROperand();

        if (leftSide == null || parentPrecedence > childPrecedence) {
            return null;
        }

        try {
            String subExpressionText = leftSide.getText() + BinaryOperatorUtils.getOperatorText(sign) + rhs.getText();
            return (JSBinaryExpression) JSChangeUtil.createExpressionFromText(expression.getProject(), subExpressionText);
        }
        catch (Throwable ignore) {
            return null;
        }
    }

    private static class ConstantSubexpressionPredicate implements JSElementPredicate {
        @Override
        @RequiredReadAction
        public boolean satisfiedBy(PsiElement element) {
            if (!(element instanceof JSElement || element.getPrevSibling() instanceof JSElement)) {
                return false;
            }

            PsiElement parent = element.getParent();

            if (!(parent instanceof JSBinaryExpression)) {
                if (element instanceof JSBinaryExpression binaryExpression
                    && binaryExpression.getLOperand() instanceof JSBinaryExpression) {
                    parent = element;
                }
                else {
                    return false;
                }
            }
            JSBinaryExpression binaryExpression = (JSBinaryExpression) parent;

            JSBinaryExpression subexpression = getSubexpression(binaryExpression);
            if (subexpression == null) {
                return false;
            }
            if (binaryExpression.equals(subexpression) && !isPartOfConstantExpression(binaryExpression)) {
                // handled by JSConstantExpressionIntention
                return false;
            }
            return ExpressionUtil.isConstantExpression(subexpression)
                && ExpressionUtil.computeConstantExpression(subexpression) != null;
        }

        private static boolean isPartOfConstantExpression(JSBinaryExpression binaryExpression) {
            PsiElement containingElement = binaryExpression.getParent();

            return containingElement instanceof JSExpression expression && ExpressionUtil.isConstantExpression(expression);
        }
    }
}