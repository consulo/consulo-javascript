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
package org.intellij.idea.lang.javascript.intention.trivialif;

import com.intellij.lang.javascript.psi.JSBlockStatement;
import com.intellij.lang.javascript.psi.JSIfStatement;
import com.intellij.lang.javascript.psi.JSReturnStatement;
import com.intellij.lang.javascript.psi.JSStatement;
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
import org.intellij.idea.lang.javascript.psiutil.ErrorUtil;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;

import java.util.List;

@ExtensionImpl
public class JSRemoveRedundantElseIntention extends JSIntention {
    @Override
    public String getId() {
        return "JSRemoveRedundantElseIntention";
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
        return JSIntentionLocalize.intentionJsRemoveRedundantElseDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsRemoveRedundantElseBefore(),
            JSIntentionLocalize.intentionJsRemoveRedundantElseAfter()
        ));
    }

    @Override
    public LocalizeValue getName() {
        return JSIntentionLocalize.trivialifRemoveRedundantElse();
    }

    @Override
    public JSElementPredicate getElementPredicate() {
        return new RemoveRedundantElsePredicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        JSIfStatement ifStatement = (JSIfStatement)element;
        JSStatement thenBranch = ifStatement.getThen();
        JSStatement elseBranch = ifStatement.getElse();

        assert (thenBranch != null);
        assert (elseBranch != null);

        String newIfText = "if (" + ifStatement.getCondition().getText() + ')' + thenBranch.getText();
        String elseText = elseBranch.getText();
        String newStatement = elseBranch instanceof JSBlockStatement
            ? elseText.substring(elseText.indexOf('{') + 1, elseText.lastIndexOf('}') - 1).trim()
            : elseText;

        JSElementFactory.addStatementAfter(ifStatement, newStatement);
        JSElementFactory.replaceStatement(ifStatement, newIfText);
    }

    private static class RemoveRedundantElsePredicate implements JSElementPredicate {
        @Override
        public boolean satisfiedBy(PsiElement element) {
            if (element instanceof JSIfStatement ifStatement && !ErrorUtil.containsError(ifStatement) && ifStatement.getElse() != null) {
                JSStatement thenBranch = ifStatement.getThen();
                while (thenBranch instanceof JSBlockStatement thenBlockStatement) {
                    JSStatement[] thenStatements = thenBlockStatement.getStatements();

                    if (thenStatements.length == 0) {
                        return true;
                    }
                    else if (thenStatements.length > 1) {
                        return false;
                    }
                    thenBranch = thenStatements[0];
                }

                return thenBranch instanceof JSReturnStatement;
            }
            return false;
        }
    }
}
