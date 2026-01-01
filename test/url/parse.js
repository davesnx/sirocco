const url = URL("https://user:pass@example.com:8080/path/to/page?foo=bar&baz=qux#section");

console.log("href:", url.href);
console.log("protocol:", url.protocol);
console.log("username:", url.username);
console.log("password:", url.password);
console.log("hostname:", url.hostname);
console.log("port:", url.port);
console.log("host:", url.host);
console.log("origin:", url.origin);
console.log("pathname:", url.pathname);
console.log("search:", url.search);
console.log("hash:", url.hash);

