function* collect(items) {
    for (const [, item] of items) {
        yield item;
    }
}
const numbers = function* () {
    yield 1;
};
async function* stream() {
    yield 2;
}
function *spaced() {
    yield 3;
}
