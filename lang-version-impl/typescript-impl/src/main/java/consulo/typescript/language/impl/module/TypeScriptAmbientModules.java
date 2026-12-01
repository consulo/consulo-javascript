/*
 * Copyright 2013-2026 consulo.io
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

package consulo.typescript.language.impl.module;

import com.intellij.lang.javascript.JSTokenTypes;
import com.intellij.lang.javascript.psi.JSElement;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.impl.library.JavaScriptLibraries;
import consulo.javascript.index.JavaScriptTextPatternIndex;
import consulo.javascript.module.resolve.JavaScriptModuleDeclarations;
import consulo.language.ast.ASTNode;
import consulo.language.ast.IElementType;
import consulo.language.impl.psi.stub.StubBasedPsiElementBase;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiFile;
import consulo.language.psi.PsiManager;
import consulo.language.psi.scope.GlobalSearchScope;
import consulo.language.psi.stub.StubElement;
import consulo.language.psi.util.PsiTreeUtil;
import consulo.language.impl.psi.PsiFileImpl;
import com.intellij.lang.javascript.psi.JSClass;
import consulo.project.DumbService;
import consulo.project.Project;
import consulo.typescript.language.TypeScriptLanguage;
import consulo.typescript.language.impl.psi.TypeScriptElementImpl;
import consulo.typescript.language.impl.psi.TypeScriptModuleUtil;
import consulo.typescript.language.psi.TypeScriptTypes;
import consulo.virtualFileSystem.VirtualFile;
import org.jspecify.annotations.Nullable;

import java.util.ArrayList;
import java.util.List;

/**
 * Modules declared by name in a declaration file - an ambient module: {@code declare module "fs" { ... }}. The module
 * is the {@code namespace_declaration} with the string name; its statements are the ones of its block. Found by
 * {@link TypeScriptAmbientModuleIndex}, so only the files declaring the name are parsed.
 *
 * @since 2026-12-01
 */
@ExtensionImpl
public class TypeScriptAmbientModules implements JavaScriptModuleDeclarations {
    @Override
    @RequiredReadAction
    public @Nullable PsiElement findModule(PsiElement context, String specifier) {
        Project project = context.getProject();
        if (DumbService.isDumb(project)) {
            return null;
        }
        GlobalSearchScope scope = JavaScriptLibraries.restrictResolveScope(context, context.getResolveScope());
        PsiManager manager = PsiManager.getInstance(project);
        for (VirtualFile virtualFile : JavaScriptTextPatternIndex.getFiles(TypeScriptAmbientModuleIndex.INDEX_ID, specifier, scope)) {
            PsiFile file = manager.findFile(virtualFile);
            PsiElement module = file == null ? null : findInFile(file, specifier);
            if (module != null) {
                return module;
            }
        }
        return null;
    }

    /**
     * The module of the name declared at the top level of the file
     */
    @RequiredReadAction
    public static @Nullable PsiElement findInFile(PsiFile file, String name) {
        // by the stub of the file: its AST isn't loaded
        StubElement<?> stub = file instanceof PsiFileImpl fileImpl ? (fileImpl.getGreenStub() != null ? fileImpl.getGreenStub() : fileImpl.getStub()) : null;
        if (stub != null) {
            for (StubElement<?> child : stub.getChildrenStubs()) {
                PsiElement element = child.getPsi();
                if (element instanceof JSClass && name.equals(getModuleName(element))) {
                    return element;
                }
            }
            return null;
        }
        for (PsiElement statement : TypeScriptModuleUtil.getTopLevelStatements(file)) {
            PsiElement candidate = statement;
            if (statement.getNode().getElementType() == TypeScriptTypes.AMBIENT_DECLARATION) {
                ASTNode namespace = statement.getNode().findChildByType(TypeScriptTypes.NAMESPACE_DECLARATION);
                candidate = namespace == null ? null : namespace.getPsi();
            }
            if (candidate != null && name.equals(getModuleName(candidate))) {
                return candidate;
            }
        }
        return null;
    }

    /**
     * {@code fs} of {@code declare module "fs" { ... }}; none for another element ({@code namespace A { ... }})
     */
    public static @Nullable String getModuleName(PsiElement element) {
        // by the stub (the quoted name of the namespace): the AST of a declaration file isn't loaded to tell
        if (!isTypeScript(element)) {
            return null;
        }
        if (element instanceof StubBasedPsiElementBase<?> stubBased) {
            if (getElementType(stubBased) != TypeScriptTypes.NAMESPACE_DECLARATION) {
                return null;
            }
            if (stubBased.getGreenStub() != null) {
                String name = element instanceof JSClass namespace ? namespace.getName() : null;
                return name != null && name.length() >= 2 && (name.charAt(0) == '"' || name.charAt(0) == '\'')
                    ? name.substring(1, name.length() - 1)
                    : null;
            }
        }
        ASTNode node = element.getNode();
        if (node == null || node.getElementType() != TypeScriptTypes.NAMESPACE_DECLARATION) {
            return null;
        }
        for (ASTNode child = node.getFirstChildNode(); child != null; child = child.getTreeNext()) {
            IElementType type = child.getElementType();
            if (type == JSTokenTypes.STRING_LITERAL || type == JSTokenTypes.SINGLE_QUOTE_STRING_LITERAL) {
                String text = child.getText();
                return text.length() >= 2 ? text.substring(1, text.length() - 1) : null;
            }
            if (type == TypeScriptTypes.BLOCK_STATEMENT) {
                break;
            }
        }
        return null;
    }

    /**
     * The element type of the stub, else of the AST: a stub based element of an element type without stubs (a reference
     * expression) has no stub type
     */
    public static @Nullable IElementType getElementType(StubBasedPsiElementBase<?> element) {
        StubElement<?> stub = element.getGreenStub();
        if (stub != null) {
            return stub.getStubType();
        }
        ASTNode node = element.getNode();
        return node != null ? node.getElementType() : null;
    }

    /**
     * An element of a TypeScript file: by the file, some elements of TypeScript (an enum) report the language they're
     * a dialect of
     */
    public static boolean isTypeScript(PsiElement element) {
        PsiFile file = element.getContainingFile();
        return file != null && file.getLanguage() == TypeScriptLanguage.INSTANCE;
    }

    public static boolean isAmbientModule(PsiElement element) {
        return getModuleName(element) != null;
    }

    /**
     * A namespace or an enum of a module declared by name ({@code window} of {@code declare module 'vscode'}), by the
     * stub parents: a container of members reached through the module
     */
    @RequiredReadAction
    public static boolean isModuleContainer(PsiElement element) {
        if (!isTypeScript(element)) {
            return false;
        }
        IElementType type = element instanceof StubBasedPsiElementBase<?> stubBased ? getElementType(stubBased)
            : element.getNode() != null ? element.getNode().getElementType() : null;
        if (type != TypeScriptTypes.NAMESPACE_DECLARATION && type != TypeScriptTypes.ENUM_DECLARATION) {
            return false;
        }
        for (PsiElement parent = PsiTreeUtil.getStubOrPsiParent(element); parent != null && !(parent instanceof PsiFile);
             parent = PsiTreeUtil.getStubOrPsiParent(parent)) {
            if (isAmbientModule(parent)) {
                return true;
            }
        }
        return false;
    }

    /**
     * The statements of the block of the module, the way {@link TypeScriptModuleUtil#getTopLevelStatements} has the ones
     * of a file
     */
    @RequiredReadAction
    public static List<PsiElement> getStatements(PsiElement module) {
        List<PsiElement> result = new ArrayList<>();
        ASTNode block = module.getNode().findChildByType(TypeScriptTypes.BLOCK_STATEMENT);
        for (PsiElement child = block == null ? null : block.getPsi().getFirstChild(); child != null; child = child.getNextSibling()) {
            if (child.getNode().getElementType() == TypeScriptTypes.STATEMENT) {
                for (PsiElement inner = child.getFirstChild(); inner != null; inner = inner.getNextSibling()) {
                    if (inner instanceof JSElement || inner instanceof TypeScriptElementImpl) {
                        result.add(inner);
                    }
                }
            }
            else if (child instanceof JSElement || child instanceof TypeScriptElementImpl) {
                result.add(child);
            }
        }
        return result;
    }
}
