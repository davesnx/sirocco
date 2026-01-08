// Test fs.watch on a directory
console.log('Testing fs.watch on directory...');

// Create a temp directory to watch
const testDir = '/tmp/sirocco-watch-dir-test';
try { fs.mkdirSync(testDir); } catch (e) {}

console.log('Watching:', testDir);

const watcher = fs.watch(testDir, (eventType, filename) => {
  console.log('Event:', eventType, 'File:', filename);
});

watcher.on('error', (err) => {
  console.log('Watcher error:', err.message);
});

// Create a file in the directory
setTimeout(() => {
  console.log('Creating file in directory...');
  fs.writeFileSync(testDir + '/test.txt', 'hello');
}, 100);

// Modify the file
setTimeout(() => {
  console.log('Modifying file...');
  fs.writeFileSync(testDir + '/test.txt', 'world');
}, 300);

// Delete the file
setTimeout(() => {
  console.log('Deleting file...');
  fs.unlinkSync(testDir + '/test.txt');
}, 500);

// Close and clean up
setTimeout(() => {
  console.log('Closing watcher...');
  watcher.close();
  fs.rmdirSync(testDir);
  console.log('Test completed!');
}, 700);


