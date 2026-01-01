const base = URL("https://example.com/dir/page.html");
const relative = URL("../other/file.js", base.href);
console.log("Base:", base.href);
console.log("Relative '../other/file.js' resolves to:", relative.href);

