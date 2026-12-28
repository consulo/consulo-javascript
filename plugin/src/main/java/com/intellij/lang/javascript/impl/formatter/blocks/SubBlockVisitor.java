/*
 * Copyright 2000-2005 JetBrains s.r.o.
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

package com.intellij.lang.javascript.impl.formatter.blocks;

import consulo.language.ast.ASTNode;
import com.intellij.lang.javascript.JSElementTypes;
import com.intellij.lang.javascript.impl.JSNodeVisitor;
import com.intellij.lang.javascript.JSTokenTypes;
import com.intellij.lang.javascript.formatter.JSCodeStyle;
import com.intellij.lang.javascript.impl.formatter.JSSpacingProcessor;
import com.intellij.lang.javascript.psi.*;
import com.intellij.lang.javascript.types.JSFileElementType;
import consulo.language.codeStyle.*;
import consulo.language.psi.PsiWhiteSpace;
import consulo.language.ast.IElementType;
import consulo.annotation.access.RequiredReadAction;
import consulo.language.psi.PsiElement;
import org.jspecify.annotations.Nullable;

import java.util.ArrayList;
import java.util.List;

/**
 * @author ven
 */
public class SubBlockVisitor extends JSNodeVisitor {
    private final List<Block> myBlocks = new ArrayList<>();
    private final CommonCodeStyleSettings mySettings;

    public SubBlockVisitor(CommonCodeStyleSettings settings) {
        mySettings = settings;
    }

    public List<Block> getBlocks() {
        return myBlocks;
    }

    @Override
    @RequiredReadAction
    public void visitElement(ASTNode node) {
        Alignment alignment = getDefaultAlignment(node);

        // the elements share the wrap, else none of them is the second one and gets on a new line
        Wrap nodeWrap = null;

        PsiElement elt = node.getPsi().getFirstChild(); // expand chameleon

        while (elt != null) {
            ASTNode child = elt.getNode();
            assert child != null;

            if (child.getElementType() != JSTokenTypes.WHITE_SPACE && child.getTextRange().getLength() > 0) {
                WrapType wrapType = getWrapType(node, child);
                if (wrapType != null && nodeWrap == null) {
                    nodeWrap = Wrap.createWrap(wrapType, isFirstElementWrapped(node));
                }
                Wrap wrap = wrapType == null ? null : nodeWrap;
                Alignment childAlignment = alignmentProjection(alignment, node, child);
                Indent childIndent = getIndent(node, child);
                myBlocks.add(new JSBlock(child, childAlignment, childIndent, wrap, mySettings));
            }

            elt = elt.getNextSibling(); // expand chameleon
        }
    }


    @Override
    public void visitDocComment(ASTNode node) {
        ASTNode child = node.getFirstChildNode();
        if (child != null && child.getElementType() == JSTokenTypes.DOC_COMMENT) {
            visit(child);
        }
        else {
            super.visitDocComment(node);
        }
    }

    @Override
    public void visitComment(ASTNode node) {
        buildCommentBlocks(node);
    }

    private void buildCommentBlocks(ASTNode node) {
        String commentText = node.getText();
        int pos = 0;
        while (pos < commentText.length()) {
            int nextPos = commentText.indexOf('\n', pos);
            if (nextPos < 0) {
                nextPos = commentText.length();
            }

            if (pos != nextPos) {
                Indent childIndent = (pos == 0) ? Indent.getNoneIndent() : Indent.getSpaceIndent(1);
                myBlocks.add(new JSDocCommentBlock(node, pos, nextPos, childIndent));
            }
            pos = nextPos + 1;
            while (pos < commentText.length() && (commentText.charAt(pos) == ' ' ||
                commentText.charAt(pos) == '\t' ||
                commentText.charAt(pos) == '\n')) {
                pos++;
            }
        }
    }

    @Nullable
    private Alignment getDefaultAlignment(ASTNode node) {
        IElementType elementType = node.getElementType();
        if (elementType == JSElementTypes.FOR_STATEMENT && mySettings.ALIGN_MULTILINE_FOR
            || elementType == JSElementTypes.PARAMETER_LIST && mySettings.ALIGN_MULTILINE_PARAMETERS
            || elementType == JSElementTypes.BINARY_EXPRESSION && mySettings.ALIGN_MULTILINE_BINARY_OPERATION
            || elementType == JSElementTypes.ASSIGNMENT_EXPRESSION && mySettings.ALIGN_MULTILINE_ASSIGNMENT
            || elementType == JSElementTypes.CONDITIONAL_EXPRESSION && mySettings.ALIGN_MULTILINE_TERNARY_OPERATION) {
            return Alignment.createAlignment();
        }

        return null;
    }

    @Nullable
    @RequiredReadAction
    private Indent getIndent(ASTNode node, ASTNode child) {
        IElementType nodeElementType = node.getElementType();

        if (nodeElementType instanceof JSFileElementType || nodeElementType == JSElementTypes.EMBEDDED_CONTENT) {
            return Indent.getNoneIndent();
        }

        if (nodeElementType == JSTokenTypes.DOC_COMMENT) {
            ASTNode treePrev = child.getTreePrev();
            if (treePrev != null && treePrev.getPsi() instanceof PsiWhiteSpace && treePrev.getText().contains("\n")) {
                return Indent.getSpaceIndent(1);
            }
            return Indent.getNoneIndent();
        }

        IElementType childElementType = child.getElementType();

        if (nodeElementType == JSElementTypes.PACKAGE_STATEMENT && !JSSpacingProcessor.NOT_A_PACKAGE_CONTENT.contains(childElementType)) {
            if (JSCodeStyle.of(mySettings.getRootSettings()).get(JSCodeStyle.INDENT_PACKAGE_CHILDREN)) {
                return Indent.getNormalIndent();
            }
            return Indent.getNoneIndent();
        }

        if (nodeElementType == JSElementTypes.ATTRIBUTE_LIST) {
            return Indent.getNoneIndent();
        }

        if (childElementType == JSElementTypes.BLOCK_STATEMENT) {
            return isShifted(getBlockBraceStyle(node)) ? Indent.getNormalIndent() : Indent.getNoneIndent();
        }

        if (childElementType == JSElementTypes.CATCH_BLOCK) {
            return Indent.getNoneIndent();
        }

        if (childElementType == JSElementTypes.CASE_CLAUSE) {
            return mySettings.INDENT_CASE_FROM_SWITCH ? Indent.getNormalIndent() : Indent.getNoneIndent();
        }

        if (nodeElementType == JSElementTypes.CASE_CLAUSE) {
            if (child.getPsi() instanceof JSStatement || JSTokenTypes.COMMENTS.contains(childElementType)) {
                return Indent.getNormalIndent();
            }
            return Indent.getNoneIndent();
        }

        if (nodeElementType == JSElementTypes.SWITCH_STATEMENT
            && (childElementType == JSTokenTypes.LBRACE || childElementType == JSTokenTypes.RBRACE)) {
            return Indent.getNoneIndent();
        }

        if (nodeElementType == JSElementTypes.IF_STATEMENT) {
            return Indent.getNoneIndent();
        }

        if (nodeElementType == JSElementTypes.WITH_STATEMENT && JSElementTypes.SOURCE_ELEMENTS.contains(childElementType)) {
            return Indent.getNormalIndent();
        }

        if (nodeElementType == JSElementTypes.DOWHILE_STATEMENT && childElementType == JSTokenTypes.WHILE_KEYWORD) {
            return Indent.getNoneIndent();
        }

        if (nodeElementType == JSElementTypes.TRY_STATEMENT && childElementType == JSTokenTypes.FINALLY_KEYWORD) {
            return Indent.getNoneIndent();
        }

        if (nodeElementType == JSElementTypes.BLOCK_STATEMENT
            || nodeElementType == JSElementTypes.CLASS
            || nodeElementType == JSElementTypes.PACKAGE_STATEMENT) {
            if (nodeElementType == JSElementTypes.BLOCK_STATEMENT) {
                // the block as a whole is shifted
                if (getBlockBraceStyle(node.getTreeParent()) == CodeStyleSettings.NEXT_LINE_SHIFTED) {
                    return Indent.getNoneIndent();
                }
            }
            else if (childElementType == JSTokenTypes.LBRACE || childElementType == JSTokenTypes.RBRACE) {
                return isShifted(mySettings.CLASS_BRACE_STYLE) ? Indent.getNormalIndent() : Indent.getNoneIndent();
            }
            if (JSElementTypes.SOURCE_ELEMENTS.contains(childElementType) || JSTokenTypes.COMMENTS.contains(childElementType)) {
                return nodeElementType == JSElementTypes.BLOCK_STATEMENT ? Indent.getNormalIndent() : getMemberIndent(mySettings);
            }
            return Indent.getNoneIndent();
        }
        else if (node.getPsi() instanceof JSLoopStatement loop) {
            if (child.getPsi() == loop.getBody()) {
                return childElementType == JSElementTypes.BLOCK_STATEMENT ? Indent.getNoneIndent() : Indent.getNormalIndent();
            }
        }

        if (JSTokenTypes.COMMENTS.contains(childElementType)) {
            return Indent.getNormalIndent();
        }
        if (childElementType == JSElementTypes.OBJECT_LITERAL_EXPRESSION) {
            return nodeElementType == JSElementTypes.ARRAY_LITERAL_EXPRESSION ? Indent.getNormalIndent() : Indent.getNoneIndent();
        }

        if (nodeElementType == JSElementTypes.XML_LITERAL_EXPRESSION) {
            return childElementType == JSElementTypes.XML_LITERAL_EXPRESSION ? Indent.getNormalIndent() : Indent.getNoneIndent();
        }

        if (nodeElementType == JSElementTypes.ARRAY_LITERAL_EXPRESSION) {
            if (childElementType == JSTokenTypes.LBRACKET || childElementType == JSTokenTypes.RBRACKET) {
                return Indent.getNoneIndent();
            }
            return Indent.getNormalIndent();
        }

        // the closing parenthesis of a multiline call or parameter list goes back to the line of the call
        if ((nodeElementType == JSElementTypes.ARGUMENT_LIST || nodeElementType == JSElementTypes.PARAMETER_LIST)
            && (childElementType == JSTokenTypes.LPAR || childElementType == JSTokenTypes.RPAR)) {
            return Indent.getNoneIndent();
        }

        if (nodeElementType == JSElementTypes.EMBEDDED_EXPRESSION) {
            if (childElementType == JSTokenTypes.LBRACE || childElementType == JSTokenTypes.RBRACE) {
                return Indent.getNoneIndent();
            }
            return Indent.getNormalIndent();
        }

        if (nodeElementType == JSElementTypes.OBJECT_LITERAL_EXPRESSION) {
            if (childElementType == JSTokenTypes.LBRACE || childElementType == JSTokenTypes.RBRACE) {
                return Indent.getNoneIndent();
            }
            return Indent.getNormalIndent();
        }
        return null;
    }

    @Nullable
    private static Alignment alignmentProjection(Alignment defaultAlignment, ASTNode parent, ASTNode child) {
        if (parent.getElementType() == JSElementTypes.FOR_STATEMENT
            && (JSElementTypes.EXPRESSIONS.contains(child.getElementType())
            || child.getElementType() == JSElementTypes.VAR_STATEMENT)) {
            return defaultAlignment;
        }
        else if (parent.getElementType() == JSElementTypes.PARAMETER_LIST && JSElementTypes.PARAMETERS.contains(child.getElementType())) {
            return defaultAlignment;
        }
        else if (parent.getPsi() instanceof JSBinaryExpression && JSElementTypes.EXPRESSIONS.contains(child.getElementType())) {
            return defaultAlignment;
        }
        else if (parent.getElementType() == JSElementTypes.CONDITIONAL_EXPRESSION
            && JSElementTypes.EXPRESSIONS.contains(child.getElementType())) {
            return defaultAlignment;
        }

        return null;
    }

    @Nullable
    @RequiredReadAction
    private WrapType getWrapType(ASTNode node, ASTNode child) {
        WrapType wrapType = null;
        if (node.getElementType() == JSElementTypes.ASSIGNMENT_EXPRESSION) {
            JSAssignmentExpression assignment = (JSAssignmentExpression)node.getPsi();
            if (child.getElementType() == assignment.getOperationSign() && mySettings.PLACE_ASSIGNMENT_SIGN_ON_NEXT_LINE
                || child.getPsi() == assignment.getROperand() && !mySettings.PLACE_ASSIGNMENT_SIGN_ON_NEXT_LINE) {
                wrapType = WrapType.byLegacyRepresentation(mySettings.ASSIGNMENT_WRAP);
            }
        }
        else if (node.getElementType() == JSElementTypes.BINARY_EXPRESSION) {
            JSBinaryExpression binary = (JSBinaryExpression)node.getPsi();
            if (child.getElementType() == binary.getOperationSign() && mySettings.BINARY_OPERATION_SIGN_ON_NEXT_LINE
                || child.getPsi() == binary.getROperand() && !mySettings.BINARY_OPERATION_SIGN_ON_NEXT_LINE) {
                wrapType = WrapType.byLegacyRepresentation(mySettings.BINARY_OPERATION_WRAP);
            }
        }
        else if (node.getElementType() == JSElementTypes.PARENTHESIZED_EXPRESSION) {
            if (child == node.findChildByType(JSTokenTypes.LPAR) && mySettings.PARENTHESES_EXPRESSION_LPAREN_WRAP) {
                wrapType = WrapType.NORMAL;
            }
            else if (child == node.findChildByType(JSTokenTypes.RPAR) && mySettings.PARENTHESES_EXPRESSION_RPAREN_WRAP) {
                wrapType = WrapType.ALWAYS;
            }
        }
        else if (node.getElementType() == JSElementTypes.ARRAY_LITERAL_EXPRESSION) {
            if (child == node.findChildByType(JSTokenTypes.LBRACE) && mySettings.ARRAY_INITIALIZER_LBRACE_ON_NEXT_LINE) {
                wrapType = WrapType.NORMAL;
            }
            else if (child == node.findChildByType(JSTokenTypes.RPAR) && mySettings.ARRAY_INITIALIZER_RBRACE_ON_NEXT_LINE) {
                wrapType = WrapType.ALWAYS;
            }
        }
        else if (node.getElementType() == JSElementTypes.CONDITIONAL_EXPRESSION) {
            IElementType elementType = child.getElementType();
            if ((mySettings.TERNARY_OPERATION_SIGNS_ON_NEXT_LINE
                && (elementType == JSTokenTypes.QUEST || elementType == JSTokenTypes.COLON))
                || (!mySettings.TERNARY_OPERATION_SIGNS_ON_NEXT_LINE && child.getPsi() instanceof JSExpression)) {
                wrapType = WrapType.byLegacyRepresentation(mySettings.TERNARY_OPERATION_WRAP);
            }
        }
        else if (node.getElementType() == JSElementTypes.CALL_EXPRESSION) {
            if (child == node.findChildByType(JSTokenTypes.LPAR) && mySettings.CALL_PARAMETERS_LPAREN_ON_NEXT_LINE) {
                wrapType = WrapType.NORMAL;
            }
            else if (child == node.findChildByType(JSTokenTypes.RPAR) && mySettings.CALL_PARAMETERS_RPAREN_ON_NEXT_LINE) {
                wrapType = WrapType.ALWAYS;
            }
        }
        else if (node.getElementType() == JSElementTypes.PARAMETER_LIST) {
            if (JSElementTypes.PARAMETERS.contains(child.getElementType())) {
                wrapType = WrapType.byLegacyRepresentation(mySettings.METHOD_PARAMETERS_WRAP);
            }
        }
        else if (node.getElementType() == JSElementTypes.FOR_STATEMENT || node.getElementType() == JSElementTypes.FOR_IN_STATEMENT) {
            if (JSElementTypes.EXPRESSIONS.contains(child.getElementType()) || child.getElementType() == JSElementTypes.VAR_STATEMENT) {
                wrapType = WrapType.byLegacyRepresentation(mySettings.FOR_STATEMENT_WRAP);
            }
        }

        return wrapType;
    }

    /**
     * The first parameter stays after the parenthesis, but an operation has something before the first element with a wrap.
     */
    private boolean isFirstElementWrapped(ASTNode node) {
        IElementType elementType = node.getElementType();
        return elementType == JSElementTypes.BINARY_EXPRESSION
            || elementType == JSElementTypes.ASSIGNMENT_EXPRESSION
            || elementType == JSElementTypes.CONDITIONAL_EXPRESSION && mySettings.TERNARY_OPERATION_SIGNS_ON_NEXT_LINE;
    }

    /**
     * @param owner what the block belongs to
     */
    private int getBlockBraceStyle(@Nullable ASTNode owner) {
        if (owner == null || !(owner.getPsi() instanceof JSFunction)) {
            return mySettings.BRACE_STYLE;
        }
        // the brace stays after the arrow
        return owner.findChildByType(JSTokenTypes.DARROW) != null ? CodeStyleSettings.END_OF_LINE : mySettings.METHOD_BRACE_STYLE;
    }

    /**
     * The braces and the members of a class have the same parent, so the shift of the braces has to be added to the one of the members.
     */
    static Indent getMemberIndent(CommonCodeStyleSettings settings) {
        CommonCodeStyleSettings.IndentOptions options = settings.getIndentOptions();
        return settings.CLASS_BRACE_STYLE == CodeStyleSettings.NEXT_LINE_SHIFTED2 && options != null
            ? Indent.getSpaceIndent(2 * options.INDENT_SIZE)
            : Indent.getNormalIndent();
    }

    private static boolean isShifted(int braceStyle) {
        return braceStyle == CodeStyleSettings.NEXT_LINE_SHIFTED || braceStyle == CodeStyleSettings.NEXT_LINE_SHIFTED2;
    }
}
