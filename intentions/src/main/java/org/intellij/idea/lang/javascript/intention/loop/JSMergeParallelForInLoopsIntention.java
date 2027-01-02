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

import com.intellij.lang.javascript.JSTokenTypes;
import com.intellij.lang.javascript.psi.JSExpression;
import com.intellij.lang.javascript.psi.JSForInStatement;
import com.intellij.lang.javascript.psi.JSStatement;
import com.intellij.lang.javascript.psi.JSVarStatement;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.intention.localize.JSIntentionLocalize;
import consulo.javascript.language.JavaScriptFileType;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.language.Language;
import consulo.language.ast.ASTNode;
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
public class JSMergeParallelForInLoopsIntention extends JSIntention {
    @Override
    public String getId() {
        return "JSMergeParallelForInLoopsIntention";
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
        return JSIntentionLocalize.intentionJsMergeParallelForInLoopsDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsMergeParallelForInLoopsBefore(),
            JSIntentionLocalize.intentionJsMergeParallelForInLoopsAfter()
        ));
    }

    @Override
    public LocalizeValue getName() {
        return JSIntentionLocalize.loopMergeParallelForInLoops();
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new MergeParallelForInLoopsPredicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        PsiElement nextElement = JSElementFactory.getNonWhiteSpaceSibling(element, true);

        assert (nextElement != null);

        JSForInStatement firstStatement = (JSForInStatement)element;
        JSForInStatement secondStatement = (JSForInStatement)nextElement;
        StringBuilder statementBuffer = new StringBuilder();

        this.mergeForInStatements(statementBuffer, firstStatement, secondStatement);
        JSElementFactory.replaceStatement(firstStatement, statementBuffer.toString());
        JSElementFactory.removeElement(secondStatement);
    }

    @RequiredReadAction
    private void mergeForInStatements(StringBuilder statementBuffer, JSForInStatement firstStatement, JSForInStatement secondStatement) {
        JSExpression variableExpression = getVariableExpression(firstStatement);
        JSVarStatement declaration = firstStatement.getDeclarationStatement();
        JSExpression collectionExpression = getCollectionExpression(firstStatement);
        JSStatement firstBody = firstStatement.getBody();
        JSStatement secondBody = secondStatement.getBody();

        statementBuffer.append("for (")
            .append((declaration == null) ? variableExpression.getText() : declaration.getText())
            .append(" in ")
            .append(collectionExpression.getText())
            .append(')');
        ControlFlowUtils.appendStatementsInSequence(statementBuffer, firstBody, secondBody);
    }

    private static class MergeParallelForInLoopsPredicate implements JSElementPredicate {
        @Override
        public boolean satisfiedBy(PsiElement element) {
            return element instanceof JSForInStatement forInStatement
                && !ErrorUtil.containsError(element)
                && JSElementFactory.getNonWhiteSpaceSibling(element, true) instanceof JSForInStatement nextForInStatement
                && !ErrorUtil.containsError(nextForInStatement)
                && forInStatementsCanBeMerged(forInStatement, nextForInStatement);
        }

        public static boolean forInStatementsCanBeMerged(JSForInStatement statement1, JSForInStatement statement2) {
            JSExpression firstVarExpression = getVariableExpression(statement1);
            JSExpression secondVarExpression = getVariableExpression(statement2);
            if (!EquivalenceChecker.expressionsAreEquivalent(firstVarExpression, secondVarExpression)) {
                return false;
            }

            JSVarStatement firstDeclaration = statement1.getDeclarationStatement();
            JSVarStatement secondDeclaration = statement2.getDeclarationStatement();
            if (!EquivalenceChecker.statementsAreEquivalent(firstDeclaration, secondDeclaration)) {
                return false;
            }

            JSExpression firstCollection = getCollectionExpression(statement1);
            JSExpression secondCollection = getCollectionExpression(statement2);
            if (!EquivalenceChecker.expressionsAreEquivalent(firstCollection, secondCollection)) {
                return false;
            }

            JSStatement firstBody = statement1.getBody();
            JSStatement secondBody = statement2.getBody();
            return firstBody == null || secondBody == null || ControlFlowUtils.canBeMerged(firstBody, secondBody);
        }
    }

    /**
     * Method provided as a workaround of a bug in the JavaScript language IDEA plugin.
     *
     * @param forInStatement the for-in statement
     * @return the for-in statement collection expression
     */
    private static JSExpression getCollectionExpression(JSForInStatement forInStatement) {
        ASTNode statementNode = forInStatement.getNode();
        ASTNode child = (statementNode == null) ? null : statementNode.getFirstChildNode();
        boolean inPassed = false;

        while (child != null) {
            if (child.getElementType() == JSTokenTypes.IN_KEYWORD) {
                inPassed = true;
            }
            if (inPassed && child.getPsi() instanceof JSExpression childExpression) {
                return childExpression;
            }
            child = child.getTreeNext();
        }

        return null;
    }

    /**
     * Method provided as a workaround of a bug in the JavaScript language IDEA plugin.
     *
     * @param forInStatement the for-in statement
     * @return the for-in statement collection expression
     */
    private static JSExpression getVariableExpression(JSForInStatement forInStatement) {
        ASTNode statementNode = forInStatement.getNode();
        ASTNode child = (statementNode == null) ? null : statementNode.getFirstChildNode();

        while (child != null) {
            if (child.getElementType() == JSTokenTypes.IN_KEYWORD) {
                return null;
            }

            if (child.getPsi() instanceof JSExpression childExpression) {
                return childExpression;
            }
            child = child.getTreeNext();
        }

        return null;
    }
}
