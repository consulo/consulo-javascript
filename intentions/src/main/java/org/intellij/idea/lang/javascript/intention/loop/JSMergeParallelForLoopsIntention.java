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
package org.intellij.idea.lang.javascript.intention.loop;

import com.intellij.lang.javascript.psi.JSExpression;
import com.intellij.lang.javascript.psi.JSForStatement;
import com.intellij.lang.javascript.psi.JSStatement;
import com.intellij.lang.javascript.psi.JSVarStatement;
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
import org.intellij.idea.lang.javascript.psiutil.ControlFlowUtils;
import org.intellij.idea.lang.javascript.psiutil.EquivalenceChecker;
import org.intellij.idea.lang.javascript.psiutil.ErrorUtil;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;

import java.util.List;

@ExtensionImpl
public class JSMergeParallelForLoopsIntention extends JSIntention {
    @Override
    public String getId() {
        return "JSMergeParallelForLoopsIntention";
    }

    @Override
    public Language getLanguage() {
        return JavaScriptLanguage.INSTANCE;
    }

    @Override
    public LocalizeValue[] getGroupPath() {
        return new LocalizeValue[]{JSIntentionLocalize.intentionGroupControlFlow()};
    }

    @Override
    public LocalizeValue getDescription() {
        return JSIntentionLocalize.intentionJsMergeParallelForLoopsDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsMergeParallelForLoopsBefore(),
            JSIntentionLocalize.intentionJsMergeParallelForLoopsAfter()
        ));
    }

    @Override
    public LocalizeValue getName() {
        return JSIntentionLocalize.loopMergeParallelForLoops();
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new MergeParallelForLoopsPredicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        PsiElement nextElement = JSElementFactory.getNonWhiteSpaceSibling(element, true);

        assert (nextElement != null);

        JSForStatement firstStatement = (JSForStatement)element;
        JSForStatement secondStatement = (JSForStatement)nextElement;
        StringBuilder statementBuffer = new StringBuilder();

        this.mergeForStatements(statementBuffer, firstStatement, secondStatement);
        JSElementFactory.replaceStatement(firstStatement, statementBuffer.toString());
        JSElementFactory.removeElement(secondStatement);
    }

    @RequiredReadAction
    private void mergeForStatements(StringBuilder statementBuffer, JSForStatement firstStatement, JSForStatement secondStatement) {
        JSExpression initialization = firstStatement.getInitialization();
        JSVarStatement varStatement = firstStatement.getVarDeclaration();
        JSExpression condition = firstStatement.getCondition();
        JSExpression update = firstStatement.getUpdate();
        JSStatement firstBody = firstStatement.getBody();
        JSStatement secondBody = secondStatement.getBody();

        statementBuffer.append("for (")
            .append((initialization == null) ? varStatement.getText() : initialization.getText())
            .append(';')
            .append(condition.getText())
            .append(';')
            .append(update.getText())
            .append(')');
        ControlFlowUtils.appendStatementsInSequence(statementBuffer, firstBody, secondBody);
    }

    private static class MergeParallelForLoopsPredicate implements JSElementPredicate {
        @Override
        public boolean satisfiedBy(PsiElement element) {
            return element instanceof JSForStatement forStatement
                && !ErrorUtil.containsError(forStatement)
                && JSElementFactory.getNonWhiteSpaceSibling(element, true) instanceof JSForStatement nextForStatement
                && !ErrorUtil.containsError(nextForStatement)
                && forStatementsCanBeMerged(forStatement, nextForStatement);
        }

        public static boolean forStatementsCanBeMerged(JSForStatement statement1, JSForStatement statement2) {
            JSExpression firstInitialization = statement1.getInitialization();
            JSExpression secondInitialization = statement2.getInitialization();
            if (!EquivalenceChecker.expressionsAreEquivalent(firstInitialization, secondInitialization)) {
                return false;
            }

            JSVarStatement firstVarStatement = statement1.getVarDeclaration();
            JSVarStatement secondVarStatement = statement2.getVarDeclaration();
            if (!EquivalenceChecker.statementsAreEquivalent(firstVarStatement, secondVarStatement)) {
                return false;
            }

            JSExpression firstCondition = statement1.getCondition();
            JSExpression secondCondition = statement2.getCondition();
            if (!EquivalenceChecker.expressionsAreEquivalent(firstCondition, secondCondition)) {
                return false;
            }

            JSExpression firstUpdate = statement1.getUpdate();
            JSExpression secondUpdate = statement2.getUpdate();
            if (!EquivalenceChecker.expressionsAreEquivalent(firstUpdate, secondUpdate)) {
                return false;
            }

            JSStatement firstBody = statement1.getBody();
            JSStatement secondBody = statement2.getBody();
            return (firstBody == null || secondBody == null || ControlFlowUtils.canBeMerged(firstBody, secondBody));
        }
    }
}
