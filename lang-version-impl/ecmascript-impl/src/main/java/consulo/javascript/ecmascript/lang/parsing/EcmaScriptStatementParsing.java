/*
 * Copyright 2013-2016 must-be.org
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

package consulo.javascript.ecmascript.lang.parsing;

import com.intellij.lang.javascript.JSElementTypes;
import com.intellij.lang.javascript.JSTokenTypes;
import consulo.javascript.ecmascript.psi.impl.EcmaScript6ElementTypes;
import consulo.javascript.lang.JavaScriptTokenSets;
import consulo.javascript.lang.parsing.Parsing;
import consulo.javascript.lang.parsing.StatementParsing;
import consulo.javascript.localize.JavaScriptLocalize;
import consulo.language.ast.IElementType;
import consulo.language.ast.TokenSet;
import consulo.language.parser.PsiBuilder;
import consulo.logging.Logger;


/**
 * @author VISTALL
 * @since 15.02.2016
 */
public class EcmaScriptStatementParsing extends StatementParsing {
    private static final Logger LOGGER = Logger.getInstance(EcmaScriptStatementParsing.class);

    public EcmaScriptStatementParsing(EcmaScriptParsingContext context) {
        super(context);
    }

    @Override
    public void parseSourceElement(PsiBuilder builder) {
        IElementType tokenType = builder.getTokenType();
        if (tokenType == JSTokenTypes.FUNCTION_KEYWORD) {
            getFunctionParsing().parseFunctionDeclaration(builder);
        }
        else if (isAsyncFunction(builder)) {
            parseAsyncFunction(builder, builder.mark(), false);
        }
        else if (tokenType == JSTokenTypes.EXPORT_KEYWORD && builder.lookAhead(1) == JSTokenTypes.DEFAULT_KEYWORD) {
            PsiBuilder.Marker mark = builder.mark();
            builder.advanceLexer();
            builder.advanceLexer();

            IElementType declarationType = builder.getTokenType();
            if (declarationType == JSTokenTypes.FUNCTION_KEYWORD || declarationType == JSTokenTypes.CLASS_KEYWORD || isAsyncFunction(builder)) {
                parseSourceElement(builder);
            }
            else {
                // export default <assignment expression>: export default { name: 'App' } is an object, not a block
                getExpressionParsing().parseAssignmentExpression(builder);
                checkForSemicolon(builder);
            }

            mark.done(EcmaScript6ElementTypes.EXPORT_DEFAULT_ASSIGMENT);
        }
        else if (tokenType == JSTokenTypes.EXPORT_KEYWORD
            && (builder.lookAhead(1) == JSTokenTypes.LBRACE || builder.lookAhead(1) == JSTokenTypes.ASTERISK)) {
            parseExportDeclaration(builder);
        }
        else if (tokenType == JSTokenTypes.EXPORT_KEYWORD) {
            PsiBuilder.Marker mark = builder.mark();
            PsiBuilder.Marker attributeMark = builder.mark();
            builder.advanceLexer();
            attributeMark.done(JSElementTypes.ATTRIBUTE_LIST);

            IElementType nextType = builder.getTokenType();
            if (nextType == JSTokenTypes.FUNCTION_KEYWORD) {
                getFunctionParsing().parseFunctionNoMarker(builder, false, mark);
            }
            else if (isAsyncFunction(builder)) {
                parseAsyncFunction(builder, mark, false);
            }
            else if (nextType == JSTokenTypes.CLASS_KEYWORD) {
                parseClassWithMarker(builder, mark, false);
            }
            else if (nextType == JSTokenTypes.VAR_KEYWORD ||
                nextType == JSTokenTypes.CONST_KEYWORD ||
                nextType == JSTokenTypes.LET_KEYWORD) {
                parseVarStatementWithMarker(builder, false, mark);
            }
            else {
                mark.error("Expected function or variable");
            }
        }
        else {
            doParseStatement(builder, true);
        }
    }

    /**
     * {@code export { a, b as c } [from 'x'];}, {@code export * [as ns] from 'x';}
     */
    private void parseExportDeclaration(PsiBuilder builder) {
        PsiBuilder.Marker mark = builder.mark();
        builder.advanceLexer();

        boolean needsFrom = false;
        if (builder.getTokenType() == JSTokenTypes.ASTERISK) {
            needsFrom = true;
            builder.advanceLexer();
            if (isContextKeyword(builder, JSTokenTypes.AS_KEYWORD)) {
                advanceContextKeyword(builder, JSTokenTypes.AS_KEYWORD);
                if (builder.getTokenType() == JSTokenTypes.IDENTIFIER) {
                    builder.advanceLexer();
                }
                else {
                    builder.error(JavaScriptLocalize.javascriptParserMessageExpectedIdentifier());
                }
            }
        }
        else {
            builder.advanceLexer();
            while (builder.getTokenType() != JSTokenTypes.RBRACE && !builder.eof()) {
                if (!isExportName(builder.getTokenType())) {
                    builder.error(JavaScriptLocalize.javascriptParserMessageExpectedIdentifier());
                    break;
                }
                PsiBuilder.Marker specifierMark = builder.mark();
                builder.advanceLexer();
                if (isContextKeyword(builder, JSTokenTypes.AS_KEYWORD)) {
                    advanceContextKeyword(builder, JSTokenTypes.AS_KEYWORD);
                    if (isExportName(builder.getTokenType())) {
                        builder.advanceLexer();
                    }
                    else {
                        builder.error(JavaScriptLocalize.javascriptParserMessageExpectedIdentifier());
                    }
                }
                specifierMark.done(EcmaScript6ElementTypes.EXPORT_SPECIFIER);

                if (builder.getTokenType() == JSTokenTypes.COMMA) {
                    builder.advanceLexer();
                }
                else if (builder.getTokenType() != JSTokenTypes.RBRACE) {
                    builder.error(JavaScriptLocalize.javascriptParserMessageExpectedComma());
                    break;
                }
            }
            Parsing.checkMatches(builder, JSTokenTypes.RBRACE, JavaScriptLocalize.javascriptParserMessageExpectedRbrace());
        }

        if (isContextKeyword(builder, JSTokenTypes.FROM_KEYWORD)) {
            advanceContextKeyword(builder, JSTokenTypes.FROM_KEYWORD);
            if (JavaScriptTokenSets.STRING_LITERALS.contains(builder.getTokenType())) {
                builder.advanceLexer();
            }
            else {
                builder.error("Expected 'from' target");
            }
        }
        else if (needsFrom) {
            builder.error("Expected 'from'");
        }

        checkForSemicolon(builder);
        mark.done(EcmaScript6ElementTypes.EXPORT_DECLARATION);
    }

    /**
     * A name of an export list: an identifier, {@code default} ({@code export { default } from}, {@code a as default})
     */
    private static boolean isExportName(IElementType tokenType) {
        return tokenType == JSTokenTypes.IDENTIFIER || tokenType == JSTokenTypes.DEFAULT_KEYWORD;
    }

    @Override
    protected boolean parseForLoopHeader(PsiBuilder builder) {
        builder.advanceLexer();

        // for await (const x of asyncIterable)
        if (isContextKeyword(builder, JSTokenTypes.AWAIT_KEYWORD)) {
            advanceContextKeyword(builder, JSTokenTypes.AWAIT_KEYWORD);
        }

        Parsing.checkMatches(builder, JSTokenTypes.LPAR, JavaScriptLocalize.javascriptParserMessageExpectedLparen());
        boolean empty;
        if (builder.getTokenType() == JSTokenTypes.VAR_KEYWORD
            || builder.getTokenType() == JSTokenTypes.LET_KEYWORD
            || builder.getTokenType() == JSTokenTypes.CONST_KEYWORD) {
            parseVarStatement(builder, true);
            empty = false;
        }
        else {
            empty = !getExpressionParsing().parseExpressionOptional(builder, false);
        }

        boolean forin = false;
        if (builder.getTokenType() == JSTokenTypes.SEMICOLON) {
            builder.advanceLexer();
            getExpressionParsing().parseExpressionOptional(builder);

            if (builder.getTokenType() == JSTokenTypes.SEMICOLON) {
                builder.advanceLexer();
            }
            else {
                builder.error(JavaScriptLocalize.javascriptParserMessageExpectedSemicolon());
            }
            getExpressionParsing().parseExpressionOptional(builder);
        }
        else if (isContextKeyword(builder, JSTokenTypes.OF_KEYWORD) || builder.getTokenType() == JSTokenTypes.IN_KEYWORD) {
            forin = true;
            if (empty) {
                builder.error(JavaScriptLocalize.javascriptParserMessageExpectedForloopLeftHandSideExpressionOrVariableDeclaration());
            }

            if (builder.getTokenType() == JSTokenTypes.IN_KEYWORD) {
                builder.advanceLexer();
            }
            else {
                advanceContextKeyword(builder, JSTokenTypes.OF_KEYWORD);
            }

            getExpressionParsing().parseExpression(builder);
        }
        else {
            builder.error(JavaScriptLocalize.javascriptParserMessageExpectedForloopInOfOrSemicolon());
        }

        Parsing.checkMatches(builder, JSTokenTypes.RPAR, JavaScriptLocalize.javascriptParserMessageExpectedRparen());
        return forin;
    }

    @Override
    protected void doParseStatement(PsiBuilder builder, boolean canHaveClasses) {
        if (canHaveClasses) {
            if (builder.getTokenType() == JSTokenTypes.IMPORT_KEYWORD) {
                parseImportStatement(builder);
                return;
            }
        }
        super.doParseStatement(builder, canHaveClasses);
    }

    private void parseImportStatement(PsiBuilder builder) {
        PsiBuilder.Marker importStatement = builder.mark();
        try {
            builder.advanceLexer();

            boolean wantFrom = true;

            if (builder.getTokenType() == JSTokenTypes.ASTERISK) {
                PsiBuilder.Marker bindingMark = builder.mark();

                builder.advanceLexer();

                if (isContextKeyword(builder, JSTokenTypes.AS_KEYWORD)) {
                    advanceContextKeyword(builder, JSTokenTypes.AS_KEYWORD);

                    if (builder.getTokenType() == JSTokenTypes.IDENTIFIER) {
                        builder.advanceLexer();
                    }
                    else {
                        builder.error(JavaScriptLocalize.javascriptParserMessageExpectedIdentifier());
                    }
                }

                bindingMark.done(EcmaScript6ElementTypes.IMPORTED_BINDING);
            }
            else if (JavaScriptTokenSets.STRING_LITERALS.contains(builder.getTokenType())) {
                builder.advanceLexer();
                wantFrom = false;
            }
            else {
                boolean firstBinding = true;

                while (!builder.eof()) {
                    if (builder.getTokenType() != JSTokenTypes.COMMA
                        && !isIdentifierToken(builder)
                        && builder.getTokenType() != JSTokenTypes.LBRACE) {
                        break;
                    }

                    if (isContextKeyword(builder, JSTokenTypes.FROM_KEYWORD)) {
                        break;
                    }

                    if (!firstBinding) {
                        Parsing.checkMatches(builder, JSTokenTypes.COMMA, JavaScriptLocalize.javascriptParserMessageExpectedComma());
                    }

                    if (builder.getTokenType() == JSTokenTypes.LBRACE) {
                        PsiBuilder.Marker namedImportsMark = builder.mark();
                        builder.advanceLexer();

                        boolean first = true;
                        while (!builder.eof()) {
                            if (builder.getTokenType() == JSTokenTypes.RBRACE) {
                                break;
                            }

                            if (!first) {
                                if (builder.getTokenType() == JSTokenTypes.COMMA) {
                                    builder.advanceLexer();
                                }
                                else {
                                    builder.error(JavaScriptLocalize.javascriptParserMessageExpectedComma());
                                }
                            }

                            first = false;

                            if (builder.getTokenType() == JSTokenTypes.IDENTIFIER) {
                                PsiBuilder.Marker importBindingMark = builder.mark();
                                builder.advanceLexer();

                                if (isContextKeyword(builder, JSTokenTypes.AS_KEYWORD)) {
                                    PsiBuilder.Marker importSpecificMark = builder.mark();
                                    advanceContextKeyword(builder, JSTokenTypes.AS_KEYWORD);

                                    if (builder.getTokenType() == JSTokenTypes.IDENTIFIER) {
                                        builder.advanceLexer();

                                        importSpecificMark.done(EcmaScript6ElementTypes.IMPORT_SPECIFIER);
                                    }
                                    else {
                                        importSpecificMark.error(JavaScriptLocalize.javascriptParserMessageExpectedIdentifier());
                                    }
                                }

                                importBindingMark.done(EcmaScript6ElementTypes.IMPORTED_BINDING);
                            }
                            else if (builder.getTokenType() != JSTokenTypes.RBRACE) {
                                builder.error(JavaScriptLocalize.javascriptParserMessageExpectedIdentifier());
                                break;
                            }
                        }

                        Parsing.checkMatches(builder, JSTokenTypes.RBRACE, JavaScriptLocalize.javascriptParserMessageExpectedRbrace());

                        namedImportsMark.done(EcmaScript6ElementTypes.NAMED_IMPORTS);
                    }
                    else if (builder.getTokenType() == JSTokenTypes.IDENTIFIER) {
                        PsiBuilder.Marker importBindingMark = builder.mark();
                        builder.advanceLexer();
                        importBindingMark.done(EcmaScript6ElementTypes.IMPORTED_BINDING);
                    }
                    else {
                        builder.error(JavaScriptLocalize.javascriptParserMessageExpectedTypename());
                        break;
                    }

                    firstBinding = false;
                }
            }

            if (wantFrom && isContextKeyword(builder, JSTokenTypes.FROM_KEYWORD)) {
                advanceContextKeyword(builder, JSTokenTypes.FROM_KEYWORD);

                if (JavaScriptTokenSets.STRING_LITERALS.contains(builder.getTokenType())) {
                    builder.advanceLexer();
                }
                else {
                    builder.error("Expected 'from' target");
                }
            }

            checkForSemicolon(builder);
        }
        finally {
            importStatement.done(EcmaScript6ElementTypes.IMPORT_DECLARATION);
        }
    }

    @Override
    protected boolean doParseStatementSub(PsiBuilder builder, boolean canHaveClasses) {
        IElementType tokenType = builder.getTokenType();
        if (canHaveClasses) {
            if (tokenType == JSTokenTypes.CLASS_KEYWORD) {
                parseClass(builder, true);
                return true;
            }
        }
        return false;
    }

    private void parseClass(PsiBuilder builder, boolean nameRequired) {
        parseClassWithMarker(builder, builder.mark(), nameRequired);
    }

    public void parseClassWithMarker(PsiBuilder builder, PsiBuilder.Marker clazz, boolean nameRequired) {
        builder.advanceLexer();

        if (builder.getTokenType() != JSTokenTypes.IDENTIFIER) {
            if (nameRequired) {
                builder.error(JavaScriptLocalize.javascriptParserMessageExpectedIdentifier());
            }
        }
        else {
            builder.advanceLexer();
        }

        if (builder.getTokenType() == JSTokenTypes.EXTENDS_KEYWORD) {
            parseReferenceList(builder);
        }

        parseClassBody(builder, BlockType.PACKAGE_OR_CLASS_BODY);
        clazz.done(JSElementTypes.CLASS);
    }

    protected void parseClassBody(PsiBuilder builder, BlockType type) {
        if (builder.getTokenType() != JSTokenTypes.LBRACE) {
            builder.error(JavaScriptLocalize.javascriptParserMessageExpectedLbrace());
            return;
        }

        builder.advanceLexer();
        while (builder.getTokenType() != JSTokenTypes.RBRACE) {
            if (builder.eof()) {
                builder.error(JavaScriptLocalize.javascriptParserMessageMissingRbrace());
                return;
            }

            // static { ... } (ES2022)
            boolean staticKeyword = builder.getTokenType() == JSTokenTypes.STATIC_KEYWORD;
            if ((staticKeyword || isContextKeyword(builder, JSTokenTypes.STATIC_KEYWORD)) && builder.lookAhead(1) == JSTokenTypes.LBRACE) {
                PsiBuilder.Marker staticBlock = builder.mark();
                if (staticKeyword) {
                    builder.advanceLexer();
                }
                else {
                    advanceContextKeyword(builder, JSTokenTypes.STATIC_KEYWORD);
                }
                getStatementParsing().parseBlock(builder);
                staticBlock.done(EcmaScript6ElementTypes.CLASS_STATIC_BLOCK);
                continue;
            }

            PsiBuilder.Marker attributeListMarker = builder.mark();
            if (expectStaticKeywordExpected(builder)) {
                attributeListMarker.done(JSElementTypes.ATTRIBUTE_LIST);
            }
            else {
                attributeListMarker.drop();
                attributeListMarker = null;
            }

            remapKeywordMethodName(builder);
            IElementType tokenType = builder.getTokenType();
            if (tokenType != JSTokenTypes.IDENTIFIER && tokenType != JSTokenTypes.MULT) {
                if (attributeListMarker != null) {
                    attributeListMarker.rollbackTo();
                }

                PsiBuilder.Marker mark = builder.mark();

                if (attributeListMarker != null) {
                    PsiBuilder.Marker temp = builder.mark();
                    expectStaticKeywordExpected(builder);
                    temp.done(JSElementTypes.ATTRIBUTE_LIST);
                }

                builder.advanceLexer();
                mark.error("Expected identifier or *");
            }
            else {
                if (attributeListMarker != null) {
                    attributeListMarker.rollbackTo();
                }

                PsiBuilder.Marker mark = builder.mark();

                if (attributeListMarker != null) {
                    PsiBuilder.Marker temp = builder.mark();
                    expectStaticKeywordExpected(builder);
                    temp.done(JSElementTypes.ATTRIBUTE_LIST);
                }

                // async m() {} / async *m() {}
                if (isContextKeyword(builder, JSTokenTypes.ASYNC_KEYWORD)
                    && (builder.lookAhead(1) == JSTokenTypes.MULT || isMethodName(builder, 1))) {
                    advanceContextKeyword(builder, JSTokenTypes.ASYNC_KEYWORD);
                }

                if (builder.getTokenType() == JSTokenTypes.MULT) {
                    builder.advanceLexer();
                }
                else {
                    if (isContextKeyword(
                        builder,
                        JSTokenTypes.GET_SET_TOKEN_SET
                    ) != null && isMethodName(builder, 1)) {
                        advanceContextKeyword(builder, JSTokenTypes.GET_SET_TOKEN_SET);
                    }
                }

                remapKeywordMethodName(builder);

                if (!JSTokenTypes.IDENTIFIER_TOKENS_SET.contains(builder.getTokenType())) {
                    builder.error(JavaScriptLocalize.javascriptParserMessageExpectedIdentifier());
                }
                else {
                    builder.advanceLexer();
                }

                getFunctionParsing().parseParameterList(builder);
                getStatementParsing().parseFunctionBody(builder);

                checkForSemicolon(builder);

                mark.done(JSElementTypes.FUNCTION_DECLARATION);
            }
        }

        builder.advanceLexer();
    }

    /**
     * {@code async function}: async is a contextual keyword (an identifier elsewhere).
     */
    public boolean isAsyncFunction(PsiBuilder builder) {
        return isContextKeyword(builder, JSTokenTypes.ASYNC_KEYWORD) && builder.lookAhead(1) == JSTokenTypes.FUNCTION_KEYWORD;
    }

    /**
     * {@code async function name() {}} with the async keyword in the function.
     */
    public void parseAsyncFunction(PsiBuilder builder, PsiBuilder.Marker functionMarker, boolean expressionContext) {
        advanceContextKeyword(builder, JSTokenTypes.ASYNC_KEYWORD);
        getFunctionParsing().parseFunctionNoMarker(builder, expressionContext, functionMarker);
    }

    /**
     * The name of a method at the step: an identifier, or a keyword followed by the parameters ({@code delete() {}})
     */
    private static boolean isMethodName(PsiBuilder builder, int step) {
        IElementType type = builder.lookAhead(step);
        return type == JSTokenTypes.IDENTIFIER || JSTokenTypes.KEYWORDS.contains(type) && builder.lookAhead(step + 1) == JSTokenTypes.LPAR;
    }

    /**
     * A keyword naming a method ({@code delete() {}}, {@code static() {}}) is an identifier
     */
    private static void remapKeywordMethodName(PsiBuilder builder) {
        if (JSTokenTypes.KEYWORDS.contains(builder.getTokenType()) && builder.lookAhead(1) == JSTokenTypes.LPAR) {
            builder.remapCurrentToken(JSTokenTypes.IDENTIFIER);
        }
    }

    private boolean expectStaticKeywordExpected(PsiBuilder builder) {
        IElementType tokenType = builder.getTokenType();
        if (tokenType == JSTokenTypes.STATIC_KEYWORD) {
            // static() {} is a method named static
            if (builder.lookAhead(1) == JSTokenTypes.LPAR) {
                return false;
            }
            builder.advanceLexer();
            return true;
        }
        else if (isContextKeyword(builder, TokenSet.create(JSTokenTypes.STATIC_KEYWORD)) != null) {
            if (isMethodName(builder, 1)) {
                advanceContextKeyword(builder, TokenSet.create(JSTokenTypes.STATIC_KEYWORD));
                return true;
            }
        }
        return false;
    }

    private void parseReferenceList(PsiBuilder builder) {
        IElementType tokenType = builder.getTokenType();
        LOGGER.assertTrue(tokenType == JSTokenTypes.EXTENDS_KEYWORD || tokenType == JSTokenTypes.IMPLEMENTS_KEYWORD);
        PsiBuilder.Marker referenceList = builder.mark();
        builder.advanceLexer();

        if (getExpressionParsing().parseSimpleExpression(builder)) {
            while (builder.getTokenType() == JSTokenTypes.COMMA) {
                builder.advanceLexer();
                if (!getExpressionParsing().parseSimpleExpression(builder)) {
                    break;
                }
            }
        }
        referenceList.done(JSElementTypes.EXTENDS_LIST);
    }
}
