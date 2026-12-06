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

package consulo.javascript.lang.parsing;

import com.intellij.lang.javascript.JSElementTypes;
import com.intellij.lang.javascript.JSTokenTypes;
import consulo.javascript.localize.JavaScriptLocalize;
import consulo.language.parser.PsiBuilder;
import org.jspecify.annotations.Nullable;

/**
 * @author max
 */
public class FunctionParsing extends Parsing {
    public FunctionParsing(JavaScriptParsingContext context) {
        super(context);
    }

    public void parseFunctionExpression(PsiBuilder builder) {
        parseFunction(builder, true);
    }

    public void parseFunctionDeclaration(PsiBuilder builder) {
        parseFunction(builder, false);
    }

    private void parseFunction(PsiBuilder builder, boolean expressionContext) {
        parseFunctionNoMarker(builder, expressionContext, builder.mark());
    }

    public void parseFunctionNoMarker(
        PsiBuilder builder,
        boolean expressionContext,
        PsiBuilder.Marker functionMarker
    ) {
        if (builder.getTokenType() == JSTokenTypes.FUNCTION_KEYWORD) {
            // function keyword may be ommited in context of get/set property definition
            builder.advanceLexer();

            // function* collect() - a generator; the * is lexed as the E4X wildcard name where a name may start
            if (builder.getTokenType() == JSTokenTypes.MULT || builder.getTokenType() == JSTokenTypes.ANY_IDENTIFIER) {
                builder.advanceLexer();
            }
        }

        // Function name

        // function get name() of an accessor (ECMAScript 4); function get(key) is a function named get
        if (!expressionContext && isIdentifierName(builder, builder.lookAhead(1))) {
            if (isContextKeyword(builder, JSTokenTypes.GET_KEYWORD)) {
                advanceContextKeyword(builder, JSTokenTypes.GET_KEYWORD);
            }
            else if (isContextKeyword(builder, JSTokenTypes.SET_KEYWORD)) {
                advanceContextKeyword(builder, JSTokenTypes.SET_KEYWORD);
            }
        }

        if (isIdentifierName(builder, builder.getTokenType())) {
            getExpressionParsing().parseQualifiedTypeName(builder, false);
        }
        else if (!expressionContext && builder.getTokenType() != JSTokenTypes.LPAR /*get/set as name*/) {
            builder.error(JavaScriptLocalize.javascriptParserMessageExpectedFunctionName());
        }

        parseParameterList(builder);

        getExpressionParsing().tryParseType(builder);

        if (builder.getTokenType() == JSTokenTypes.SEMICOLON) {
            builder.advanceLexer();
        }
        else {
            getStatementParsing().parseFunctionBody(builder);
        }

        functionMarker.done(expressionContext ? JSElementTypes.FUNCTION_EXPRESSION : JSElementTypes.FUNCTION_DECLARATION);
    }

    public void parseParameterList(PsiBuilder builder) {
        PsiBuilder.Marker parameterList;
        if (builder.getTokenType() != JSTokenTypes.LPAR) {
            builder.error(JavaScriptLocalize.javascriptParserMessageExpectedLparen());
            parameterList = builder.mark(); // To have non-empty parameters list at all the time.
            parameterList.done(JSElementTypes.PARAMETER_LIST);
            return;
        }
        else {
            parameterList = builder.mark();
            builder.advanceLexer();
        }

        boolean first = true;
        while (builder.getTokenType() != JSTokenTypes.RPAR) {
            if (first) {
                first = false;
            }
            else if (builder.getTokenType() == JSTokenTypes.COMMA) {
                builder.advanceLexer();
            }
            else {
                builder.error(JavaScriptLocalize.javascriptParserMessageExpectedCommaOrRparen());
                break;
            }

            parseParameter(builder, null);
        }

        if (builder.getTokenType() == JSTokenTypes.RPAR) {
            builder.advanceLexer();
        }

        parameterList.done(JSElementTypes.PARAMETER_LIST);
    }

    public void parseParameter(PsiBuilder builder, PsiBuilder.@Nullable Marker parameterMarker) {
        if (parameterMarker == null) {
            parameterMarker = builder.mark();
        }

        if (builder.getTokenType() == JSTokenTypes.DOT_DOT_DOT) {
            builder.advanceLexer();
        }

        if (builder.getTokenType() == JSTokenTypes.IDENTIFIER) {
            builder.advanceLexer();
            getExpressionParsing().tryParseType(builder);
            if (builder.getTokenType() == JSTokenTypes.EQ) {
                builder.advanceLexer();
                getExpressionParsing().parseSimpleExpression(builder);
            }
            parameterMarker.done(JSElementTypes.FORMAL_PARAMETER);
        }
        else if (builder.getTokenType() == JSTokenTypes.LBRACE) {
            parseDeconstructionParameter(builder, parameterMarker);
        }
        else {
            builder.error(JavaScriptLocalize.javascriptParserMessageExpectedFormalParameterName());
            parameterMarker.drop();
        }
    }

    protected void parseDeconstructionParameter(PsiBuilder builder, PsiBuilder.Marker mark) {
        PsiBuilder.Marker desctructionObjectMarker = builder.mark();
        builder.advanceLexer();

        boolean first = true;
        while (!builder.eof()) {
            if (builder.getTokenType() == JSTokenTypes.RBRACE) {
                break;
            }

            if (!first) {
                Parsing.checkMatches(builder, JSTokenTypes.COMMA, JavaScriptLocalize.javascriptParserMessageExpectedComma());
            }

            first = false;

            if (isIdentifierToken(builder)) {
                PsiBuilder.Marker propertyMarker = builder.mark();
                PsiBuilder.Marker varMarker = builder.mark();
                builder.advanceLexer();
                varMarker.done(JSElementTypes.FORMAL_PARAMETER);
                propertyMarker.done(JSElementTypes.DESTRUCTURING_SHORTHANDED_PROPERTY);
            }
            else {
                PsiBuilder.Marker err = builder.mark();
                builder.advanceLexer();
                err.error(JavaScriptLocalize.javascriptParserMessageExpectedIdentifier());
            }
        }

        Parsing.checkMatches(builder, JSTokenTypes.RBRACE, JavaScriptLocalize.javascriptParserMessageExpectedRbrace());

        desctructionObjectMarker.done(JSElementTypes.DESTRUCTURING_OBJECT);

        mark.done(JSElementTypes.DESTRUCTURING_PARAMETER);
    }
}
