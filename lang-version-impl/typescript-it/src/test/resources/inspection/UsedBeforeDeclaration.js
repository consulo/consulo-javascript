function beforeUse(f) {
    f(<error descr="com.sixrr.inspectjs.InspectionJSLocalize@block.scoped.variable.used.before.declaration.error.string">a</error>, <error descr="com.sixrr.inspectjs.InspectionJSLocalize@block.scoped.variable.used.before.declaration.error.string">b</error>);
    let a = 1;
    const b = new <error descr="com.sixrr.inspectjs.InspectionJSLocalize@class.used.before.declaration.error.string">K</error>();
    class K {
    }
    const later = () => c;
    const c = 1;
    return later;
}

// the declarations of an immediately invoked function in an initializer are not of the variable initialized
const CRC_TABLE = (() => {
    const table = new Uint32Array(256);
    for (let n = 0; n < 256; n++) {
        let c = n;
        for (let k = 0; k < 8; k++) {
            c = (c & 1) ? (0xEDB88320 ^ (c >>> 1)) : (c >>> 1);
        }
        table[n] = c >>> 0;
    }
    return table;
})();

const self = (() => <error descr="com.sixrr.inspectjs.InspectionJSLocalize@block.scoped.variable.used.before.declaration.error.string">self</error>)();
