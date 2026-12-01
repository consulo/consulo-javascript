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

package consulo.javascript.psi.resolve;

import com.intellij.lang.javascript.psi.JSExpression;
import consulo.annotation.access.RequiredReadAction;
import consulo.annotation.component.ComponentScope;
import consulo.annotation.component.ExtensionAPI;
import consulo.language.psi.PsiElement;

import java.util.List;

/**
 * The members of the type of a JavaScript qualifier by the declarations of another language: {@code output.destroy()}
 * of {@code const output = fs.createWriteStream(file)} is a member of the {@code WriteStream} that
 * {@code createWriteStream} of {@code @types/node} returns. Asked when the qualifier has no JavaScript type.
 *
 * @since 2026-12-01
 */
@ExtensionAPI(ComponentScope.APPLICATION)
public interface JavaScriptTypeMembers {
    /**
     * @return the members of that name of the type of the qualifier, empty when the type isn't known
     */
    @RequiredReadAction
    List<PsiElement> findMembers(JSExpression qualifier, String name);

    /**
     * Whether any member of the qualifier is fine: its value is of a dynamic type ({@code any} of TypeScript - what
     * {@code JSON.parse} returns), so a member name can't be checked
     */
    @RequiredReadAction
    default boolean isDynamic(JSExpression qualifier) {
        return false;
    }
}
