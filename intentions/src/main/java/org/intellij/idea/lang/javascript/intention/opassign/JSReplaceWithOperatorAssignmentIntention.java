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
package org.intellij.idea.lang.javascript.intention.opassign;

import com.intellij.lang.javascript.JSTokenTypes;
import com.intellij.lang.javascript.psi.JSAssignmentExpression;
import com.intellij.lang.javascript.psi.JSBinaryExpression;
import com.intellij.lang.javascript.psi.JSDefinitionExpression;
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
import org.intellij.idea.lang.javascript.psiutil.*;

import java.util.List;

@ExtensionImpl
public class JSReplaceWithOperatorAssignmentIntention extends JSMutablyNamedIntention {
    @Override
    public String getId() {
        return "JSReplaceWithOperatorAssignmentIntention";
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
        return JSIntentionLocalize.intentionJsReplaceWithOperatorAssignmentDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsReplaceWithOperatorAssignmentBefore(),
            JSIntentionLocalize.intentionJsReplaceWithOperatorAssignmentAfter()
        ));
    }

    @Override
    protected LocalizeValue getBasicText() {
        return JSIntentionLocalize.opassignReplaceWithOperatorAssignment();
    }

    @Override
    @RequiredReadAction
    public LocalizeValue getTextForElement(PsiElement element) {
        JSAssignmentExpression exp = (JSAssignmentExpression)element;
        JSBinaryExpression rhs = (JSBinaryExpression)exp.getROperand();
        assert (rhs != null);
        IElementType sign = rhs.getOperationSign();

        return JSIntentionLocalize.opassignReplaceWithOperatorAssignmentMessage(BinaryOperatorUtils.getOperatorText(sign));
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new Predicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        JSAssignmentExpression exp = (JSAssignmentExpression)element;
        JSBinaryExpression rhs = (JSBinaryExpression)exp.getROperand();
        JSExpression lhs = exp.getLOperand();

        assert (rhs != null);

        IElementType sign = rhs.getOperationSign();
        String operand = BinaryOperatorUtils.getOperatorText(sign);
        JSExpression rhsrhs = rhs.getROperand();

        assert (rhsrhs != null);

        JSElementFactory.replaceExpression(exp, lhs.getText() + operand + '=' + rhsrhs.getText());
    }

    private static class Predicate implements JSElementPredicate {
        @Override
        @RequiredReadAction
        public boolean satisfiedBy(PsiElement element) {
            if (!(element instanceof JSAssignmentExpression) || ErrorUtil.containsError(element)) {
                return false;
            }
            JSAssignmentExpression assignment = (JSAssignmentExpression)element;
            IElementType tokenType = assignment.getOperationSign();
            if (!JSTokenTypes.EQ.equals(tokenType)) {
                return false;
            }
            JSExpression lhs = assignment.getLOperand();
            JSExpression rhs = assignment.getROperand();

            if (lhs instanceof JSDefinitionExpression definitionExpression) {
                lhs = definitionExpression.getExpression();
            }
            if (lhs == null || !(rhs instanceof JSBinaryExpression)) {
                return false;
            }
            JSBinaryExpression binaryRhs = (JSBinaryExpression)rhs;
            JSExpression rhsRhs = binaryRhs.getROperand();
            JSExpression rhsLhs = binaryRhs.getLOperand();

            if (rhsRhs == null) {
                return false;
            }

            IElementType rhsTokenType = binaryRhs.getOperationSign();

            return !JSTokenTypes.OROR.equals(rhsTokenType)
                && !JSTokenTypes.ANDAND.equals(rhsTokenType)
                && !SideEffectChecker.mayHaveSideEffects(lhs)
                && EquivalenceChecker.expressionsAreEquivalent(lhs, rhsLhs);
        }
    }
}
