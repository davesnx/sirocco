const url = URL("https://example.com?foo=bar&baz=qux");

console.log("get('foo'):", url.searchParams.get('foo'));
console.log("get('baz'):", url.searchParams.get('baz'));
console.log("has('foo'):", url.searchParams.has('foo'));
console.log("has('nonexistent'):", url.searchParams.has('nonexistent'));

url.searchParams.append('new', 'value');
console.log("After append:", url.searchParams.toString());

url.searchParams.set('foo', 'updated');
console.log("After set:", url.searchParams.toString());

url.searchParams.delete('baz');
console.log("After delete:", url.searchParams.toString());

