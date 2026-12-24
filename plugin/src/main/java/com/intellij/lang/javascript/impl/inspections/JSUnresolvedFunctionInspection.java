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

package com.intellij.lang.javascript.impl.inspections;

import consulo.ui.UIAccess;
import com.intellij.lang.javascript.JSTokenTypes;
import com.intellij.lang.javascript.JavaScriptSupportLoader;
import com.intellij.lang.javascript.flex.XmlBackedJSClassImpl;
import com.intellij.lang.javascript.impl.flex.AddImportECMAScriptClassOrFunctionAction;
import com.intellij.lang.javascript.impl.validation.JSAnnotatingVisitor;
import com.intellij.lang.javascript.inspections.qucikFixes.BaseCreateFix;
import com.intellij.lang.javascript.psi.*;
import com.intellij.lang.javascript.psi.resolve.JSImportHandlingUtil;
import com.intellij.lang.javascript.psi.resolve.JSResolveUtil;
import com.intellij.lang.javascript.psi.util.JSUtils;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.codeEditor.Editor;
import consulo.javascript.ide.codeInsight.JavaScriptQuickFixFactory;
import consulo.javascript.language.JavaScriptFeature;
import consulo.javascript.language.JavaScriptVersionUtil;
import consulo.javascript.psi.JSDeclaredTypeNameProvider;
import consulo.javascript.localize.JavaScriptLocalize;
import consulo.language.ast.IElementType;
import consulo.language.editor.inspection.LocalQuickFix;
import consulo.language.editor.inspection.ProblemDescriptor;
import consulo.language.editor.inspection.ProblemHighlightType;
import consulo.language.editor.inspection.ProblemsHolder;
import consulo.language.editor.inspection.localize.InspectionLocalize;
import consulo.language.editor.intention.preview.IntentionPreviewInfo;
import consulo.language.editor.template.Template;
import consulo.language.editor.template.TemplateManager;
import consulo.language.ast.ASTNode;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiFile;
import consulo.language.psi.ResolveResult;
import consulo.language.psi.StubBasedPsiElement;
import consulo.language.psi.stub.StubElement;
import consulo.language.psi.util.PsiTreeUtil;
import consulo.localize.LocalizeValue;
import consulo.project.Project;
import consulo.ui.annotation.RequiredUIAccess;
import consulo.xml.language.XmlFileType;
import org.jspecify.annotations.Nullable;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.function.BiFunction;

/**
 * @author Maxim.Mossienko
 */
@ExtensionImpl
public class JSUnresolvedFunctionInspection extends JSInspection {
    private static final String SHORT_NAME = "JSUnresolvedFunction";

    @Override
    public LocalizeValue getGroupDisplayName() {
        return InspectionLocalize.inspectionGeneralToolsGroupName();
    }

    @Override
    public LocalizeValue getDisplayName() {
        return JavaScriptLocalize.jsUnresolvedFunctionInspectionName();
    }

    @Override
    public String getShortName() {
        return SHORT_NAME;
    }

    @Override
    protected JSElementVisitor createVisitor(final ProblemsHolder holder) {
        return new JSElementVisitor() {
            @Override
            @RequiredReadAction
            public void visitJSCallExpression(JSCallExpression node) {
                if (node.getMethodExpression() instanceof JSReferenceExpression methodRefExpr) {
                    ResolveResult[] resolveResults = methodRefExpr.multiResolve(false);

                    boolean noCompleteResolve = true;

                    boolean inNewExpression = node instanceof JSNewExpression;
                    for (ResolveResult r : resolveResults) {
                        if (r.isValidResult()) {
                            noCompleteResolve = false;

                            PsiElement element = r.getElement();

                            // a TypeScript declaration knows its call and construct signatures (declare var Date:
                            // DateConstructor): not the Function / Class types of ActionScript
                            if (element instanceof JSVariable variable && !(variable instanceof JSDeclaredTypeNameProvider)) {
                                String typeText = variable.getTypeString();

                                if (typeText != null && !"*".equals(typeText) && !allowMemberReference(inNewExpression, typeText)) {
                                    holder.newProblem(JavaScriptLocalize.javascriptTermDoesNotEvaluateToFunction())
                                        .range(methodRefExpr.getReferenceNameElement())
                                        .highlightType(getHighlightTypeForTypeOrSignatureProblem(node))
                                        .create();
                                }
                            }
                            else if (element instanceof JSFunction function && function.isGetProperty()) {
                                String typeText = function.getReturnTypeString();

                                if (!allowMemberReference(inNewExpression, typeText)) {
                                    JSArgumentList argumentList = node.getArgumentList();
                                    LocalQuickFix fixes[] = LocalQuickFix.EMPTY_ARRAY;

                                    if (argumentList != null) {
                                        fixes = new LocalQuickFix[]{
                                            new JSAnnotatingVisitor.RemoveASTNodeFix(
                                                argumentList.getNode(),
                                                JavaScriptLocalize.javascriptTermDoesNotEvaluateToFunction2Fix()
                                            )
                                        };
                                    }

                                    holder.newProblem(JavaScriptLocalize.javascriptTermDoesNotEvaluateToFunction2())
                                        .range(methodRefExpr.getReferenceNameElement())
                                        .highlightType(getHighlightTypeForTypeOrSignatureProblem(node))
                                        .withFixes(fixes)
                                        .create();
                                }
                            }
                            break;
                        }
                    }
                    JavaScriptQuickFixFactory javaScriptQuickFixFactory = JavaScriptQuickFixFactory.byElement(methodRefExpr);

                    if (resolveResults.length == 0 || noCompleteResolve) {
                        JSExpression qualifier = methodRefExpr.getQualifier();
                        List<LocalQuickFix> quickFixes = new ArrayList<>();
                        String refName = methodRefExpr.getReferencedName();

                        if (myOnTheFly
                            && (qualifier == null || qualifier instanceof JSThisExpression || JSUtils.isLHSExpression(qualifier))) {
                            if (node.getMethodExpression().getParent() instanceof JSCallExpression) {
                                boolean simpleJs = !JavaScriptVersionUtil.containsFeature(methodRefExpr, JavaScriptFeature.CLASS);

                                if (!inNewExpression || simpleJs) {
                                    quickFixes.add(javaScriptQuickFixFactory.createFunctionOrMethodFix(refName, true));
                                }

                                if (qualifier == null) {
                                    if (simpleJs) {
                                        quickFixes.add(javaScriptQuickFixFactory.createFunctionOrMethodFix(refName, false));
                                    }
                                    else {
                                        quickFixes.add(new AddImportECMAScriptClassOrFunctionAction(null, methodRefExpr));
                                        if (inNewExpression) {
                                            quickFixes.add(new CreateClassOrInterfaceAction(methodRefExpr, false));
                                        }
                                    }
                                }
                            }
                        }

                        PsiElement referenceNameElement = methodRefExpr.getReferenceNameElement();

                        if (referenceNameElement != null) {
                            holder.newProblem(
                                    inNewExpression
                                        ? JavaScriptLocalize.javascriptUnresolvedTypeNameMessage(refName)
                                        : JavaScriptLocalize.javascriptUnresolvedFunctionNameMessage(refName)
                                )
                                .range(referenceNameElement)
                                .highlightType(getUnresolveReferenceHighlightType(qualifier, node))
                                .withFixes(quickFixes.size() > 0 ? quickFixes.toArray(new LocalQuickFix[quickFixes.size()]) : null)
                                .create();
                        }
                    }
                    else {
                        PsiElement element = resolveResults[0].getElement();

                        if (inNewExpression && element instanceof JSClass jsClass && jsClass.isInterface()) {
                            holder.newProblem(JavaScriptLocalize.javascriptInterfaceCanNotBeInstantiatedMessage())
                                .range(methodRefExpr.getReferenceNameElement())
                                .highlightType(getUnresolveReferenceHighlightType(methodRefExpr.getQualifier(), node))
                                .create();
                        }
                        else {
                            checkFunction(node, element, holder);
                        }
                    }
                }
                else if (node.getMethodExpression() instanceof JSSuperExpression superExpression) {
                    PsiElement element = superExpression.getReference().resolve();

                    if (element != null) {
                        checkFunction(node, element, holder);
                    }
                }
                else if (node.getMethodExpression() instanceof JSNewExpression newExpression) {
                    if (newExpression.getMethodExpression() instanceof JSReferenceExpression methodRefExpr) {
                        ResolveResult[] results = methodRefExpr.multiResolve(false);
                        PsiElement element = results.length > 0 ? results[0].getElement() : null;
                        if (element instanceof JSFunction function && function.isConstructor()
                            || element instanceof JSClass) {

                            holder.newProblem(JavaScriptLocalize.javascriptTermDoesNotEvaluateToFunction())
                                .range(node.getMethodExpression())
                                .highlightType(getUnresolveReferenceHighlightType(null, node))
                                .create();
                        }
                    }
                }

                super.visitJSCallExpression(node);
            }

            @Override
            @RequiredReadAction
            public void visitJSAssignmentExpression(JSAssignmentExpression node) {
                JSExpression lOperand = node.getLOperand();
                if (lOperand == null) {
                    return;
                }

                JSExpression rOperand = node.getROperand();
                if (rOperand == null) {
                    return;
                }

                PsiFile containingFile = node.getContainingFile();
                if (containingFile.getLanguage() != JavaScriptSupportLoader.ECMA_SCRIPT_L4) {
                    return;
                }
                String expressionType = null;

                if (lOperand instanceof JSDefinitionExpression definition
                    && definition.getExpression() instanceof JSReferenceExpression refExpr
                    && JSResolveUtil.unwrapProxy(refExpr.resolve()) instanceof JSNamedElement namedElement) {

                    expressionType = JSResolveUtil.getTypeFromSetAccessor(namedElement);
                    if (expressionType != null) {
                        expressionType = JSImportHandlingUtil.resolveTypeName(expressionType, namedElement);
                    }
                }

                if (expressionType == null) {
                    expressionType = JSResolveUtil.getQualifiedExpressionType(lOperand, containingFile);
                }
                checkExpressionIsAssignableToType(
                    rOperand,
                    expressionType,
                    holder,
                    containingFile,
                    JavaScriptLocalize::javascriptAssignedExpressionTypeMismatch
                );
            }

            @Override
            @RequiredReadAction
            public void visitJSReturnStatement(JSReturnStatement node) {
                JSExpression expression = node.getExpression();
                if (expression == null) {
                    return;
                }

                JSFunction fun = PsiTreeUtil.getParentOfType(node, JSFunction.class);
                if (fun == null) {
                    return; // TODO: complain about it
                }
                String typeString = fun.getReturnTypeString();
                if (typeString == null) {
                    return;
                }
                PsiFile containingFile = fun.getContainingFile();
                if (containingFile.getLanguage() != JavaScriptSupportLoader.ECMA_SCRIPT_L4) {
                    return;
                }

                checkExpressionIsAssignableToType(
                    expression,
                    JSImportHandlingUtil.resolveTypeName(typeString, fun),
                    holder,
                    containingFile,
                    JavaScriptLocalize::javascriptReturnedExpressionTypeMismatch
                );
            }

            @Override
            @RequiredReadAction
            public void visitJSVariable(JSVariable node) {
                JSExpression initializer = node.getInitializer();
                if (initializer == null) {
                    return;
                }
                checkExpressionIsAssignableToVariable(
                    node,
                    initializer,
                    holder,
                    node.getContainingFile(),
                    JavaScriptLocalize::javascriptInitializerTypeMismatch
                );
            }

            @Override
            @RequiredReadAction
            public void visitJSBinaryExpression(JSBinaryExpression node) {
                IElementType sign = node.getOperationSign();

                if (sign == JSTokenTypes.AS_KEYWORD || sign == JSTokenTypes.IS_KEYWORD) {
                    if (node.getROperand() instanceof JSReferenceExpression refExpr) {
                        ResolveResult[] results = refExpr.multiResolve(false);

                        if (results.length > 0 && results[0].getElement() instanceof JSVariable) {
                            checkTypeIs(refExpr, refExpr, holder, "Class");
                        }
                    }
                }
            }

            @Override
            @RequiredReadAction
            public void visitJSForInStatement(JSForInStatement node) {
                if (!node.isForEach()) {
                    JSVarStatement statement = node.getDeclarationStatement();

                    if (statement != null) {
                        String expressionType =
                            JSResolveUtil.getQualifiedExpressionType(node.getCollectionExpression(), node.getContainingFile());
                        boolean isDictionary = "flash.utils.Dictionary".equals(expressionType);

                        for (JSVariable var : statement.getVariables()) {
                            PsiElement typeElement = var.getTypeElement();
                            String typeElementText;

                            if (typeElement != null
                                && "Array".equals(expressionType)
                                && ("Object".equals(typeElementText = typeElement.getText()) || "*".equals(typeElementText))) {
                                holder.newProblem(JavaScriptLocalize.javascriptIncorrectArrayTypeInForin())
                                    .range(typeElement)
                                    .highlightType(ProblemHighlightType.GENERIC_ERROR_OR_WARNING)
                                    .create();
                                continue;
                            }

                            if (isDictionary && typeElement != null && "Object".equals(typeElement.getText())) {
                                continue;
                            }
                            checkTypeIs(typeElement, typeElement, holder, "XMLList".equals(expressionType) ? "XML" : "String");
                        }
                    }
                }
            }
        };
    }

    private static boolean allowMemberReference(boolean inNewExpression, String typeText) {
        return ("Class".equals(typeText) && inNewExpression) || "Function".equals(typeText);
    }

    @RequiredReadAction
    private static void checkTypeIs(PsiElement type, PsiElement node, ProblemsHolder holder, String typeName) {
        if (type instanceof JSReferenceExpression refExpr) {
            String expressionType = JSResolveUtil.getQualifiedExpressionType(refExpr, refExpr.getContainingFile());
            if (!typeName.equals(expressionType)) {
                holder.newProblem(JavaScriptLocalize.javascriptIncorrectVariableTypeMismatch(typeName, expressionType))
                    .range(node)
                    .highlightType(getHighlightTypeForTypeOrSignatureProblem(node))
                    .create();
            }
        }
        else if (type != null) {
            holder.newProblem(JavaScriptLocalize.javascriptIncorrectVariableTypeMismatch(typeName, type.getText()))
                .range(node)
                .highlightType(getHighlightTypeForTypeOrSignatureProblem(node))
                .create();
        }
    }

    @RequiredReadAction
    private static void checkTypeIs(JSExpression rOperand, PsiElement node, ProblemsHolder holder, String typeName) {
        String expressionType = JSResolveUtil.getQualifiedExpressionType(rOperand, rOperand.getContainingFile());
        if (!typeName.equals(expressionType)) {
            holder.registerProblem(
                node,
                JavaScriptLocalize.javascriptBinaryOperandTypeMismatch(typeName, expressionType).get(),
                getHighlightTypeForTypeOrSignatureProblem(node)
            );
        }
    }

    @RequiredReadAction
    static ProblemHighlightType getUnresolveReferenceHighlightType(@Nullable JSExpression qualifier, JSExpression node) {
        JSClass jsClass;

        PsiFile containingFile = node.getContainingFile();
        if (qualifier != null) {
            jsClass = JSResolveUtil.findClassOfQualifier(qualifier, containingFile);

            if (jsClass == null && qualifier instanceof JSReferenceExpression referenceExpression) {
                ResolveResult[] results = referenceExpression.multiResolve(false);

                if (results.length != 0) {
                    PsiElement resultElement = results[0].getElement();
                    String type = null;

                    if (resultElement instanceof JSVariable variable) {
                        type = variable.getTypeString();
                    }
                    else if (resultElement instanceof JSFunction function) {
                        type = function.getReturnTypeString();
                    }

                    if ("*".equals(type)) {
                        return ProblemHighlightType.LIKE_UNKNOWN_SYMBOL;
                    }
                    jsClass = JSResolveUtil.getClassOfContext(resultElement);
                }
            }
        }
        else {
            jsClass = JSResolveUtil.getClassOfContext(node);
        }

        boolean ecmaL4File = containingFile.getLanguage() == JavaScriptSupportLoader.ECMA_SCRIPT_L4;

        if (jsClass != null && ecmaL4File
            && (!(jsClass instanceof XmlBackedJSClassImpl) || jsClass.getContainingFile().getFileType() == XmlFileType.INSTANCE)) {
            JSAttributeList attributeList = jsClass.getAttributeList();
            if (attributeList == null || !attributeList.hasModifier(JSAttributeList.ModifierType.DYNAMIC)) {
                return ProblemHighlightType.ERROR;
            }
        }

        if (ecmaL4File && jsClass == null && node.getParent() instanceof JSReferenceList) {
            return ProblemHighlightType.ERROR;
        }
        return ProblemHighlightType.LIKE_UNKNOWN_SYMBOL;
    }

    @RequiredReadAction
    private static void checkFunction(JSCallExpression node, PsiElement element, ProblemsHolder holder) {
        if (element instanceof JSFunction function) {
            // the overloads of a declaration file (XMLHttpRequest.open with 2 or 5 parameters): the one the arguments fit
            List<JSFunction> overloads = getOverloads(function);
            if (overloads.size() > 1) {
                for (JSFunction overload : overloads) {
                    JSParameterList parameterList = overload.getParameterList();
                    if (parameterList != null && acceptsArgumentCount(node, parameterList.getParameters())) {
                        checkFunctionSignature(node, overload, holder);
                        return;
                    }
                }
            }
            checkFunctionSignature(node, function, holder);
        }
        else if (element instanceof JSClass jsClass) {
            if (node instanceof JSNewExpression || node.getMethodExpression() instanceof JSSuperExpression) {
                // the constructors of the class (constructor(range, text) of a declaration), else of the class it extends
                List<JSFunction> constructors = findConstructors(jsClass, new HashSet<>());
                if (constructors == null) {
                    return;
                }
                if (constructors.isEmpty()) {
                    checkCallParameters(node, JSParameter.EMPTY_ARRAY, false, holder);
                    return;
                }
                for (JSFunction constructor : constructors) {
                    JSParameterList parameterList = constructor.getParameterList();
                    if (parameterList != null && acceptsArgumentCount(node, parameterList.getParameters())) {
                        checkFunctionSignature(node, constructor, holder);
                        return;
                    }
                }
                checkFunctionSignature(node, constructors.get(0), holder);
            }
            else {
                JSArgumentList argumentList = node.getArgumentList();
                if (argumentList == null || argumentList.getArguments().length != 1) {
                    holder.newProblem(JavaScriptLocalize.javascriptInvalidNumberOfParameters("one"))
                        .range(argumentList != null ? argumentList : node)
                        .highlightType(getHighlightTypeForTypeOrSignatureProblem(node))
                        .create();
                }
            }
        }
    }

    /**
     * The constructors of a class ({@code constructor(...)}), else the ones it inherits; empty for a class of none; null
     * when they can't be told (a super class that doesn't resolve)
     */
    @RequiredReadAction
    private static @Nullable List<JSFunction> findConstructors(JSClass jsClass, Set<JSClass> visited) {
        if (!visited.add(jsClass)) {
            return null;
        }
        // by the tree: the constructors aren't members of a class of a declaration
        List<JSFunction> constructors = new ArrayList<>();
        for (JSFunction function : PsiTreeUtil.findChildrenOfType(jsClass, JSFunction.class)) {
            if ((function.isConstructor() || CONSTRUCTOR.equals(function.getName()))
                && PsiTreeUtil.getParentOfType(function, JSClass.class) == jsClass) {
                constructors.add(function);
            }
        }
        if (!constructors.isEmpty()) {
            return constructors;
        }
        JSReferenceList extendsList = jsClass.getExtendsList();
        if (extendsList == null || extendsList.getReferenceTexts().length == 0) {
            return constructors;
        }
        JSClass[] superClasses = jsClass.getSuperClasses();
        return superClasses.length == 0 ? null : findConstructors(superClasses[0], visited);
    }

    private static final String CONSTRUCTOR = "constructor";

    @RequiredReadAction
    private static void checkFunctionSignature(JSCallExpression node, JSFunction function, ProblemsHolder holder) {
        if (!function.isGetProperty() || !"Function".equals(function.getReturnTypeString())) {
            JSParameterList parameterList = function.getParameterList();

            if (parameterList != null) {
                checkCallParameters(node, parameterList.getParameters(), function.isReferencesArguments(), holder);
            }
        }
    }

    /**
     * The functions of the same name in the container of a function (its overloads, with itself): by the stubs of a
     * declaration file.
     */
    @RequiredReadAction
    private static List<JSFunction> getOverloads(JSFunction function) {
        String name = function.getName();
        StubElement<?> stub = name != null && function instanceof StubBasedPsiElement<?> stubBased ? stubBased.getStub() : null;
        StubElement<?> parentStub = stub == null ? null : stub.getParentStub();
        List<JSFunction> result = new ArrayList<>();
        if (parentStub != null) {
            for (StubElement<?> child : parentStub.getChildrenStubs()) {
                if (child.getPsi() instanceof JSFunction sibling && name.equals(sibling.getName())) {
                    result.add(sibling);
                }
            }
        }
        else if (name != null && function.getParent() != null) {
            // the AST is loaded: the functions of the container, also the ones wrapped by a statement (export function f
            // of a declare module "x" block)
            PsiElement container = function.getParent();
            while (container.getParent() != null && !(container instanceof JSBlockStatement || container instanceof JSClass
                || container instanceof PsiFile || container.getParent() instanceof JSClass)) {
                container = container.getParent();
            }
            collectFunctions(container, name, OVERLOAD_WRAPPER_DEPTH, result);
        }
        return result.isEmpty() ? List.of(function) : result;
    }

    // the statement and export nodes around a function of a block
    private static final int OVERLOAD_WRAPPER_DEPTH = 3;

    @RequiredReadAction
    private static void collectFunctions(PsiElement container, String name, int depth, List<JSFunction> result) {
        for (PsiElement child = container.getFirstChild(); child != null; child = child.getNextSibling()) {
            if (child instanceof JSFunction sibling) {
                if (name.equals(sibling.getName())) {
                    result.add(sibling);
                }
            }
            else if (depth > 1 && !(child instanceof JSBlockStatement || child instanceof JSClass)) {
                collectFunctions(child, name, depth - 1, result);
            }
        }
    }

    /**
     * Whether the number of arguments of a call fits the parameters (optional and rest parameters).
     */
    @RequiredReadAction
    private static boolean acceptsArgumentCount(JSCallExpression node, JSParameter[] parameters) {
        JSArgumentList argumentList = node.getArgumentList();
        int count = argumentList != null ? argumentList.getArguments().length : 0;
        int required = 0;
        for (JSParameter parameter : parameters) {
            if (parameter.isRest()) {
                return count >= required;
            }
            if (!parameter.isOptional()) {
                required++;
            }
        }
        return count >= required && count <= parameters.length;
    }

    @RequiredReadAction
    private static void checkCallParameters(
        JSCallExpression node,
        JSParameter[] parameters,
        boolean functionReferencesArguments,
        ProblemsHolder holder
    ) {
        JSArgumentList argumentList = node.getArgumentList();
        JSExpression[] expressions = argumentList != null ? argumentList.getArguments() : JSExpression.EMPTY_ARRAY;

        boolean lastIsRest = false;
        int minParameterLength = 0;
        int maxParameterLength = parameters.length;

        for (int i = 0; i < parameters.length; ++i) {
            JSParameter parameter = parameters[i];
            if (parameter.isOptional()) {
                break;
            }

            if (i == parameters.length - 1 && parameter.isRest()) {
                lastIsRest = true;
                maxParameterLength = Integer.MAX_VALUE;
                break;
            }
            minParameterLength++;
        }

        if (!lastIsRest && parameters.length > 0 && parameters[parameters.length - 1].isRest()) {
            lastIsRest = true;
            maxParameterLength = Integer.MAX_VALUE;
        }

        if ((expressions.length < minParameterLength || expressions.length > maxParameterLength) && !functionReferencesArguments) {
            String s = (lastIsRest ? minParameterLength + " or more " : String.valueOf(minParameterLength) +
                (minParameterLength != maxParameterLength ? ".." + maxParameterLength : ""));
            holder.registerProblem(
                argumentList != null ? argumentList : node,
                JavaScriptLocalize.javascriptInvalidNumberOfParameters(s).get(),
                getHighlightTypeForTypeOrSignatureProblem(node)
            );
        }
        else {
            int i = 0;
            PsiFile containingFile = node.getContainingFile();

            for (JSParameter p : parameters) {
                if (i == expressions.length) {
                    break;
                }
                if (p.isRest()) {
                    break;
                }
                checkExpressionIsAssignableToVariable(
                    p,
                    expressions[i],
                    holder,
                    containingFile,
                    JavaScriptLocalize::javascriptArgumentTypeMismatch
                );
                ++i;
            }
        }
    }

    @RequiredReadAction
    private static void checkExpressionIsAssignableToVariable(
        JSVariable p,
        JSExpression expr,
        ProblemsHolder holder,
        PsiFile containingFile,
        BiFunction<Object, Object, LocalizeValue> messageGenerator
    ) {
        String typeString = p.getTypeString();
        // a type parameter (on<K extends keyof Events>(event: K)): any type of its constraint, not a class
        if (typeString != null && isTypeParameter(p, typeString.trim())) {
            return;
        }
        String parameterTypeResolved = JSImportHandlingUtil.resolveTypeName(typeString, p);
        checkExpressionIsAssignableToType(
            expr,
            parameterTypeResolved,
            holder,
            containingFile,
            messageGenerator
        );
    }

    /**
     * Whether the name is a type parameter of a declaration around the variable: of its function, of the class or
     * interface of that function
     */
    @RequiredReadAction
    private static boolean isTypeParameter(JSVariable variable, String name) {
        for (PsiElement parent = variable.getParent(); parent != null && !(parent instanceof PsiFile); parent = parent.getParent()) {
            if (!(parent instanceof JSFunction || parent instanceof JSClass)) {
                continue;
            }
            JSGenericSignature typeParameters = PsiTreeUtil.getChildOfType(parent, JSGenericSignature.class);
            for (ASTNode parameter = typeParameters == null ? null : typeParameters.getNode().getFirstChildNode(); parameter != null;
                 parameter = parameter.getTreeNext()) {
                // <K extends keyof T = string>: the name is the first word
                String text = parameter.getText().trim();
                int end = 0;
                while (end < text.length() && Character.isJavaIdentifierPart(text.charAt(end))) {
                    end++;
                }
                if (end > 0 && name.equals(text.substring(0, end))) {
                    return true;
                }
            }
        }
        return false;
    }

    @RequiredReadAction
    private static void checkExpressionIsAssignableToType(
        JSExpression expr,
        String type,
        ProblemsHolder holder,
        PsiFile containingFile,
        BiFunction<Object, Object, LocalizeValue> messageGenerator
    ) {
        type = toCheckedTypeName(type);
        if ("*".equals(type) || type == null) {
            return; // optimization
        }
        String expressionType = JSResolveUtil.getQualifiedExpressionType(expr, containingFile);

        if (!JSResolveUtil.isAssignableType(type, expressionType, containingFile)) {
            holder.newProblem(messageGenerator.apply(type, expressionType))
                .range(expr)
                .highlightType(getHighlightTypeForTypeOrSignatureProblem(expr))
                .withFix(new JSInsertCastFix(type))
                .create();
        }
    }

    /**
     * The type name the assignability check understands: TypeScript primitives ({@code string}, {@code boolean}) are
     * the JavaScript classes of the expression types ({@code String}, {@code Boolean}); types this check can't evaluate
     * (unions, generics, literal and function types, {@code any}) aren't checked (null).
     */
    @Nullable
    private static String toCheckedTypeName(@Nullable String type) {
        if (type == null) {
            return null;
        }
        String trimmed = type.trim();
        switch (trimmed) {
            case "string":
                return "String";
            case "number":
                return "Number";
            case "boolean":
                return "Boolean";
            case "object":
                return "Object";
            case "any":
            case "unknown":
            case "never":
            case "void":
            case "undefined":
            case "null":
            case "bigint":
            case "symbol":
                return null;
            default:
                break;
        }
        for (int i = 0; i < trimmed.length(); i++) {
            if ("|&<>[](){}'\"`=?:,".indexOf(trimmed.charAt(i)) >= 0) {
                return null;
            }
        }
        return trimmed;
    }

    @RequiredReadAction
    private static ProblemHighlightType getHighlightTypeForTypeOrSignatureProblem(PsiElement node) {
        if (node.getContainingFile().getLanguage() == JavaScriptSupportLoader.ECMA_SCRIPT_L4) {
            return ProblemHighlightType.GENERIC_ERROR;
        }
        return ProblemHighlightType.GENERIC_ERROR_OR_WARNING;
    }

    private static class JSInsertCastFix implements LocalQuickFix {
        private final String type;

        public JSInsertCastFix(String type) {
            this.type = type;
        }

        @Override
        public LocalizeValue getName() {
            return JavaScriptLocalize.javascriptInsertCastFix();
        }

        @Override
        @RequiredUIAccess
        public void applyFix(Project project, ProblemDescriptor descriptor) {
            PsiElement element = descriptor.getPsiElement();
            String shortenedType = JSResolveUtil.getShortenedType(this.type, element);
            TemplateManager templateManager = TemplateManager.getInstance(project);
            Template template = templateManager.createTemplate("", "", shortenedType + "($SELECTION$)");
            template.setToReformat(true);

            int offset = element.getTextOffset();
            int length = element.getTextLength();
            String text = element.getText();
            UIAccess uiAccess = UIAccess.current();
            // the editor is not available at once, the template is started when the file is opened
            BaseCreateFix.getEditorAsync(project, element.getContainingFile()).whenCompleteAsync((editor, error) -> {
                if (error != null || editor == null || editor.isDisposed() || project.isDisposed()
                    || offset + length > editor.getDocument().getTextLength()) {
                    return;
                }
                editor.getSelectionModel().setSelection(offset, offset + length);
                editor.getCaretModel().moveToOffset(offset);
                templateManager.startTemplate(editor, text, template);
            }, uiAccess);
        }

        @Override
        @RequiredReadAction
        public IntentionPreviewInfo generatePreview(Project project, ProblemDescriptor previewDescriptor) {
            return IntentionPreviewInfo.EMPTY;
        }
    }
}
