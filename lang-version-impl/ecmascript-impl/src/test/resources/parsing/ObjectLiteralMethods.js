const o = {
    async [provide](document, position) {
        return position;
    },
    *[Symbol.iterator]() {},
    async *gen() {},
    get [key]() {
        return 1;
    },
    set [key](v) {},
    async: 1,
    get() {},
    set: 2,
    async,
    'quoted'() {},
    async 'other'() {}
};
