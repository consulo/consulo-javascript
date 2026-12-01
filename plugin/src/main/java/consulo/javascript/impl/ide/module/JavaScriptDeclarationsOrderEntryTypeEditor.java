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

package consulo.javascript.impl.ide.module;

import consulo.annotation.component.ExtensionImpl;
import consulo.ide.setting.module.CustomOrderEntryTypeEditor;
import consulo.javascript.module.declarations.JavaScriptDeclarations;
import consulo.javascript.module.declarations.JavaScriptDeclarationsOrderEntryModel;
import consulo.module.content.layer.orderEntry.CustomOrderEntry;
import consulo.platform.base.icon.PlatformIconGroup;
import consulo.ui.ex.ColoredTextContainer;
import consulo.ui.ex.SimpleTextAttributes;

import java.util.function.Consumer;

/**
 * The declarations a framework adds to a module ({@code @types/vscode}, the auto-imports of Nuxt) in the project view
 * and the dependencies of the module: a library, red when its roots are gone.
 *
 * @since 2026-12-01
 */
@ExtensionImpl
public class JavaScriptDeclarationsOrderEntryTypeEditor implements CustomOrderEntryTypeEditor<JavaScriptDeclarationsOrderEntryModel> {
    @Override
    public String getOrderTypeId() {
        return JavaScriptDeclarations.TYPE_ID;
    }

    @Override
    public Consumer<ColoredTextContainer> getRenderer(CustomOrderEntry<JavaScriptDeclarationsOrderEntryModel> orderEntry,
                                                      JavaScriptDeclarationsOrderEntryModel model) {
        return container -> {
            container.setIcon(PlatformIconGroup.nodesPplib());
            container.append(model.getName(), !model.getRoots().isEmpty() ? SimpleTextAttributes.REGULAR_ATTRIBUTES : SimpleTextAttributes.ERROR_ATTRIBUTES);
        };
    }
}
