package consulo.javascript.debugger.cdt;

import com.github.kklisura.cdt.protocol.types.runtime.Properties;
import com.github.kklisura.cdt.protocol.types.runtime.PropertyDescriptor;
import com.github.kklisura.cdt.protocol.types.runtime.RemoteObject;
import com.github.kklisura.cdt.protocol.types.runtime.RemoteObjectType;
import consulo.execution.debug.frame.*;
import consulo.execution.debug.frame.presentation.XValuePresentation;
import consulo.execution.debug.icon.ExecutionDebugIconGroup;
import consulo.ui.image.Image;
import org.jspecify.annotations.Nullable;

import java.util.List;

/**
 * @author VISTALL
 * @since 2026-02-15
 */
public class CDTRemoteObjectValue extends XNamedValue {
    @Nullable
    private final RemoteObject myRemoteObject;

    private final CDTProcessBase myProcess;

    public CDTRemoteObjectValue(String name, @Nullable RemoteObject remoteObject, CDTProcessBase process) {
        super(name);
        myRemoteObject = remoteObject;
        myProcess = process;
    }

    @Override
    public void computeChildren(XCompositeNode node) {
        fill(myRemoteObject, node, myProcess);
    }

    public static void fill(RemoteObject remoteObject, XCompositeNode node, CDTProcessBase process) {
        if (remoteObject == null) {
            return;
        }

        if (remoteObject.getType() != RemoteObjectType.OBJECT) {
            node.addChildren(XValueChildrenList.EMPTY, true);
            return;
        }

        process.invoke(devTools -> {
            String objectId = remoteObject.getObjectId();

            Properties properties = devTools.getRuntime().getProperties(objectId);

            List<PropertyDescriptor> result = properties.getResult();

            XValueChildrenList list = new XValueChildrenList();

            for (PropertyDescriptor propertyDescriptor : result) {
                RemoteObject value = propertyDescriptor.getValue();

                list.add(new CDTRemoteObjectValue(propertyDescriptor.getName(), value, process));
            }

            node.addChildren(list, true);
        });
    }

    protected Image getObjectIcon() {
        return ExecutionDebugIconGroup.nodeValue();
    }

    @Override
    public void computePresentation(XValueNode node, XValuePlace place) {
        if (myRemoteObject == null) {
            node.setPresentation(getObjectIcon(), null, "null", false);
            return;
        }

        if (myRemoteObject.getType() == RemoteObjectType.OBJECT) {
            String description = myRemoteObject.getDescription();
            // a null value is an object without an id
            boolean isNull = myRemoteObject.getObjectId() == null;
            node.setPresentation(getObjectIcon(), null, isNull ? "null" : description != null ? description : "", !isNull);
        }
        else {
            node.setPresentation(ExecutionDebugIconGroup.nodePrimitive(), new XValuePresentation() {
                @Override
                public void renderValue(XValueTextRenderer renderer) {
                    switch (myRemoteObject.getType()) {
                        case STRING:
                            renderer.renderStringValue(String.valueOf(myRemoteObject.getValue()));
                            break;
                        case NUMBER:
                        case BIGINT:
                            // the description is the JavaScript form of the number (3, NaN, 10n), the value is a java double
                            String description = myRemoteObject.getDescription();
                            renderer.renderNumericValue(description != null ? description : String.valueOf(myRemoteObject.getValue()));
                            break;
                        case BOOLEAN:
                            renderer.renderKeywordValue(String.valueOf(myRemoteObject.getValue()));
                            break;
                        case UNDEFINED:
                            renderer.renderKeywordValue("undefined");
                            break;
                        case FUNCTION:
                            renderer.renderValue(functionSignature(myRemoteObject.getDescription()));
                            break;
                        case SYMBOL:
                            renderer.renderValue(String.valueOf(myRemoteObject.getDescription()));
                            break;
                    }
                }
            }, myRemoteObject.getType() == RemoteObjectType.OBJECT);
        }
    }

    /**
     * The head of a function description, {@code function render() { ... }} becomes {@code function render()}.
     */
    private static String functionSignature(@Nullable String description) {
        if (description == null) {
            return "function";
        }
        int body = description.indexOf('{');
        String head = body > 0 ? description.substring(0, body) : description;
        int lineEnd = head.indexOf('\n');
        return (lineEnd > 0 ? head.substring(0, lineEnd) : head).trim();
    }
}
