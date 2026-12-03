/**
 * @author VISTALL
 * @since 2026-02-15
 */
module consulo.javascript.browser.debugger.impl {
    requires consulo.javascript.debugger.impl;

    requires com.google.gson;

    requires cdt.java.client;

    requires consulo.javascript.cdt.debugger.impl;

    requires consulo.builtin.web.server.api;

    requires consulo.compiler.api;

    requires consulo.web.browser.api;

    opens consulo.javascript.debugger.browser to consulo.util.xml.serializer, consulo.execution.api;

    opens consulo.javascript.debugger.browser.transport to com.google.gson;
}