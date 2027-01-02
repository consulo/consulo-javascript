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
package org.intellij.idea.lang.javascript.intention.braces;

import com.intellij.lang.javascript.psi.*;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.intention.localize.JSIntentionLocalize;
import consulo.javascript.language.JavaScriptFileType;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.language.Language;
import consulo.language.editor.intention.IntentionExample;
import consulo.language.psi.PsiComment;
import consulo.language.psi.PsiElement;
import consulo.language.util.IncorrectOperationException;
import consulo.localize.LocalizeValue;
import org.intellij.idea.lang.javascript.intention.JSElementPredicate;
import org.intellij.idea.lang.javascript.intention.JSMutablyNamedIntention;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;

import java.util.List;

@ExtensionImpl
public class JSRemoveBracesIntention extends JSMutablyNamedIntention {
    @Override
    public String getId() {
        return "JSRemoveBracesIntention";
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
        return JSIntentionLocalize.intentionJsRemoveBracesDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsRemoveBracesBefore(),
            JSIntentionLocalize.intentionJsRemoveBracesAfter()
        ));
    }

    @Override
    protected LocalizeValue getBasicText() {
        return JSIntentionLocalize.bracesRemove();
    }

    @Override
    protected JSElementPredicate getElementPredicate() {
        return new RemoveBracesPredicate();
    }

    @Override
    @RequiredReadAction
    protected LocalizeValue getTextForElement(PsiElement element) {
        JSElement parent = (JSElement)element.getParent();
        String keyword;

        assert (parent != null);

        if (parent instanceof JSIfStatement ifStatement) {
            JSStatement elseBranch = ifStatement.getElse();

            keyword = element.equals(elseBranch) ? "else" : "if";
        }
        else {
            PsiElement keywordChild = parent.getFirstChild();

            assert (keywordChild != null);
            keyword = keywordChild.getText();
        }

        return JSIntentionLocalize.bracesRemoveMessage(keyword);
    }

    @Override
    @RequiredReadAction
    protected void processIntention(PsiElement element) throws IncorrectOperationException {
        JSBlockStatement blockStatement = (JSBlockStatement)element;
        JSStatement[] statements = blockStatement.getStatements();
        JSStatement statement = statements[0];

        // handle comments
        JSElement parent = (JSElement)blockStatement.getParent();

        assert (parent != null);

        JSElement grandParent = (JSElement)parent.getParent();

        assert (grandParent != null);

        PsiElement sibling = statement.getFirstChild();

        assert (sibling != null);

        sibling = sibling.getNextSibling();
        while (sibling != null && !sibling.equals(statement)) {
            if (sibling instanceof PsiComment) {
                grandParent.addBefore(sibling, parent);
            }
            sibling = sibling.getNextSibling();
        }

        PsiElement lastChild = blockStatement.getLastChild();

        if (lastChild instanceof PsiComment) {
            JSElement nextSibling = (JSElement)parent.getNextSibling();

            grandParent.addAfter(lastChild, nextSibling);
        }

        String text = statement.getText();
        JSElementFactory.replaceStatement(blockStatement, text);
    }

    public static class RemoveBracesPredicate implements JSElementPredicate {
        @Override
        public boolean satisfiedBy(PsiElement element) {
            if (!(element instanceof JSBlockStatement blockStatement)) {
                return false;
            }

            PsiElement parent = blockStatement.getParent();

            return (parent instanceof JSIfStatement || parent instanceof JSWhileStatement || parent instanceof JSDoWhileStatement
                || parent instanceof JSForStatement || parent instanceof JSForInStatement)
                && isSingleNonVarStatement(blockStatement.getStatements());
        }

        private boolean isSingleNonVarStatement(JSStatement[] statements) {
            return statements.length == 1 && !(statements[0] instanceof JSVarStatement);
        }
    }
}