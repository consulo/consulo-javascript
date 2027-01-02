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
public class JSAddBracesIntention extends JSMutablyNamedIntention {
    @Override
    public String getId() {
        return "JSAddBracesIntention";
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
        return JSIntentionLocalize.intentionJsAddBracesDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsAddBracesBefore(),
            JSIntentionLocalize.intentionJsAddBracesAfter()
        ));
    }

    @Override
    protected JSElementPredicate getElementPredicate() {
        return new AddBracesPredicate();
    }

    @Override
    protected LocalizeValue getBasicText() {
        return JSIntentionLocalize.bracesAdd();
    }

    @Override
    @RequiredReadAction
    protected LocalizeValue getTextForElement(PsiElement element) {
        JSElement parent = (JSElement)element.getParent();
        String keyword;

        assert (parent != null);

        if (parent instanceof JSIfStatement ifStatement) {
            JSStatement elseBranch = ifStatement.getElse();

            keyword = (element.equals(elseBranch) ? "else" : "if");
        }
        else {
            PsiElement firstChild = parent.getFirstChild();

            assert (firstChild != null);
            keyword = firstChild.getText();
        }

        return JSIntentionLocalize.bracesAddMessage(keyword);
    }

    @Override
    @RequiredReadAction
    protected void processIntention(PsiElement element) throws IncorrectOperationException {
        if (!(element instanceof JSStatement statement)) {
            return;
        }
        JSElement parent = (JSElement)element.getParent();
        String text = element.getText();
        String newText = parent.getLastChild() instanceof PsiComment
            ? '{' + text + "\n}"
            : '{' + text + '}';
        JSElementFactory.replaceStatement(statement, newText);
    }

    private static class AddBracesPredicate implements JSElementPredicate {
        @Override
        public boolean satisfiedBy(PsiElement element) {
            if (!(element instanceof JSStatement)
                || element instanceof JSBlockStatement
                || !(element.getParent() instanceof JSElement parent)) {
                return false;
            }

            if (parent instanceof JSIfStatement ifStatement) {
                return !(element instanceof JSIfStatement && element.equals(ifStatement.getElse()));
            }

            if (parent instanceof JSForStatement || parent instanceof JSForInStatement) {
                return element.equals(((JSLoopStatement)parent).getBody());
            }

            return parent instanceof JSWhileStatement || parent instanceof JSDoWhileStatement;
        }
    }
}