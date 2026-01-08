// Test fs.watch
console.log('Testing fs.watch...');

// Create a temp file to watch
const testFile = '/tmp/sirocco-watch-test.txt';
fs.writeFileSync(testFile, 'initial content');

console.log('Watching:', testFile);

const watcher = fs.watch(testFile, (eventType, filename) => {
  console.log('Event:', eventType, 'File:', filename);
});

watcher.on('error', (err) => {
  console.log('Watcher error:', err.message);
});

watcher.on('close', () => {
  console.log('Watcher closed');
});

// Modify the file after a short delay
setTimeout(() => {
  console.log('Modifying file...');
  fs.writeFileSync(testFile, 'modified content');
}, 100);

// Close the watcher after another delay
setTimeout(() => {
  console.log('Closing watcher...');
  watcher.close();

  // Clean up
  fs.unlinkSync(testFile);
  console.log('Test completed!');
}, 500);


