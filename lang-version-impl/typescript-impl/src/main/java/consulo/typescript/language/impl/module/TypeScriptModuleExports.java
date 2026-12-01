package consulo.typescript.language.impl.module;

import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ExtensionImpl;
import consulo.javascript.module.resolve.JavaScriptModuleExports;
import consulo.language.ast.IElementType;
import consulo.language.impl.psi.stub.StubBasedPsiElementBase;
import consulo.language.psi.PsiElement;
import consulo.language.psi.PsiFile;
import consulo.typescript.language.TypeScriptLanguage;
import consulo.typescript.language.impl.psi.TypeScriptModuleUtil;
import consulo.typescript.language.impl.psi.TypeScriptResolveUtil;
import consulo.typescript.language.psi.TypeScriptTypes;

import java.util.List;
import java.util.Set;

/**
 * The exports of TypeScript modules and declaration files, by the export table of their file stub.
 *
 * @since 2026-10-31
 */
@ExtensionImpl
public class TypeScriptModuleExports implements JavaScriptModuleExports {
    @Override
    public boolean accepts(PsiFile module) {
        return module.getLanguage() == TypeScriptLanguage.INSTANCE;
    }

    @Override
    @RequiredReadAction
    public void collectExports(PsiFile module, String name, List<PsiElement> result, Set<JavaScriptModuleExports.Visit> visited) {
        TypeScriptModuleUtil.collectExports(module, name, result, visited);
    }

    /**
     * A module declared by name ({@code declare module "fs" { ... }}), a namespace or an enum of TypeScript: the
     * members a JavaScript file reaches through a module ({@code vscode.window.showInformationMessage})
     */
    @Override
    public boolean acceptsDeclaration(PsiElement module) {
        return TypeScriptAmbientModules.isAmbientModule(module) || TypeScriptAmbientModules.isModuleContainer(module) || isTreeContainer(module);
    }

    /**
     * A namespace or an enum of a tree (of a module declared by name: {@code window} of {@code declare module 'vscode'});
     * one of a stub (a global namespace of lib.*.d.ts, Reflect) is left to the global resolve, its AST isn't loaded
     */
    private static boolean isTreeContainer(PsiElement element) {
        if (element.getLanguage() != TypeScriptLanguage.INSTANCE) {
            return false;
        }
        if (element instanceof StubBasedPsiElementBase<?> stubBased) {
            if (stubBased.getGreenStub() != null) {
                return false;
            }
            IElementType type = stubBased.getNode().getElementType();
            return type == TypeScriptTypes.NAMESPACE_DECLARATION || type == TypeScriptTypes.ENUM_DECLARATION;
        }
        return TypeScriptResolveUtil.isEnumOrNamespace(element);
    }

    @Override
    @RequiredReadAction
    public void collectDeclarationExports(PsiElement module, String name, List<PsiElement> result, Set<JavaScriptModuleExports.Visit> visited) {
        if (TypeScriptAmbientModules.isAmbientModule(module)) {
            TypeScriptModuleUtil.collectExports(module, name, result, visited);
        }
        else {
            result.addAll(TypeScriptResolveUtil.findQualifiedMembers(module, name));
        }
    }
}
