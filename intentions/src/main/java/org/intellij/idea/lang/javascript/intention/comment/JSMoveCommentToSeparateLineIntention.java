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
package org.intellij.idea.lang.javascript.intention.comment;

import com.intellij.lang.javascript.JSTokenTypes;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.intention.localize.JSIntentionLocalize;
import consulo.javascript.language.JavaScriptFileType;
import consulo.javascript.language.JavaScriptLanguage;
import consulo.language.Language;
import consulo.language.ast.IElementType;
import consulo.language.editor.intention.IntentionExample;
import consulo.language.psi.PsiComment;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiWhiteSpace;
import consulo.language.util.IncorrectOperationException;
import consulo.localize.LocalizeValue;
import org.intellij.idea.lang.javascript.intention.JSElementPredicate;
import org.intellij.idea.lang.javascript.intention.JSIntention;
import org.intellij.idea.lang.javascript.psiutil.JSElementFactory;
import org.intellij.idea.lang.javascript.psiutil.TreeUtil;

import java.util.List;

@ExtensionImpl
public class JSMoveCommentToSeparateLineIntention extends JSIntention {
    @Override
    public String getId() {
        return "JSMoveCommentToSeparateLineIntention";
    }

    @Override
    public Language getLanguage() {
        return JavaScriptLanguage.INSTANCE;
    }

    @Override
    public LocalizeValue[] getGroupPath() {
        return new LocalizeValue[]{JSIntentionLocalize.intentionGroupComments()};
    }

    @Override
    public LocalizeValue getDescription() {
        return JSIntentionLocalize.intentionJsMoveCommentToSeparateLineDescription();
    }

    @Override
    public List<IntentionExample> getExamples() {
        return List.of(new IntentionExample(
            JavaScriptFileType.INSTANCE,
            JSIntentionLocalize.intentionJsMoveCommentToSeparateLineBefore(),
            JSIntentionLocalize.intentionJsMoveCommentToSeparateLineAfter()
        ));
    }

    @Override
    public LocalizeValue getName() {
        return JSIntentionLocalize.commentMoveCommentToSeparateLine();
    }

    @Override
    protected JSElementPredicate getElementPredicate() {
        return new CommentOnLineWithSourcePredicate();
    }

    @Override
    @RequiredReadAction
    public void processIntention(PsiElement element) throws IncorrectOperationException {
        PsiComment selectedComment = (PsiComment)element;
        PsiElement elementToCheck = selectedComment;
        PsiWhiteSpace whiteSpace;

        while (true) {
            elementToCheck = TreeUtil.getPrevLeaf(elementToCheck);
            if (elementToCheck == null) {
                return;
            }
            if (isLineBreakWhiteSpace(elementToCheck)) {
                whiteSpace = (PsiWhiteSpace)elementToCheck;
                break;
            }
        }

        PsiElement commentElement = JSElementFactory.addElementBefore(whiteSpace, selectedComment.getText());
        JSElementFactory.addElementBefore(commentElement, "\n");

        JSElementFactory.removeElement(selectedComment);
    }

    @RequiredReadAction
    private static boolean isLineBreakWhiteSpace(PsiElement element) {
        return (element instanceof PsiWhiteSpace && containsLineBreak(element.getText()));
    }

    private static boolean containsLineBreak(String text) {
        return (text.indexOf((int)'\n') >= 0 || text.indexOf((int)'\r') >= 0);
    }

    private static class CommentOnLineWithSourcePredicate implements JSElementPredicate {
        @Override
        @RequiredReadAction
        public boolean satisfiedBy(PsiElement element) {
            if (!(element instanceof PsiComment)) {
                return false;
            }
            PsiComment comment = (PsiComment)element;
            IElementType type = comment.getTokenType();

            if (!(JSTokenTypes.C_STYLE_COMMENT.equals(type) || JSTokenTypes.END_OF_LINE_COMMENT.equals(type))) {
                return false; // can't move JSP comments
            }

            PsiElement prevSibling = TreeUtil.getPrevLeaf(element);
            if (!(prevSibling instanceof PsiWhiteSpace)) {
                return true;
            }
            String prevSiblingText = prevSibling.getText();
            if (prevSiblingText.indexOf('\n') < 0 && prevSiblingText.indexOf('\r') < 0) {
                return true;
            }
            PsiElement nextSibling = TreeUtil.getNextLeaf(element);
            if (!(nextSibling instanceof PsiWhiteSpace)) {
                return true;
            }
            String nextSiblingText = nextSibling.getText();
            return (nextSiblingText.indexOf('\n') < 0 && nextSiblingText.indexOf('\r') < 0);
        }
    }
}
