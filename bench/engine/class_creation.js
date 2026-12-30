// bench/engine/class_creation.js — Object instantiation and method dispatch
// Tests: Construct, prototype methods, prototype chain, constructor calls
// (Rewritten to use function constructors + prototype instead of class syntax)

// --- Simple constructor instantiation ---
function Point(x, y) {
  this.x = x;
  this.y = y;
}
Point.prototype.distanceTo = function(other) {
  let dx = this.x - other.x;
  let dy = this.y - other.y;
  return Math.sqrt(dx * dx + dy * dy);
};

var points = [];
for (let i = 0; i < 5000; i++) {
  points.push(new Point(i, i * 2));
}
if (points.length !== 5000) throw new Error("create: expected 5000, got " + points.length);

// --- Method calls on instances ---
var origin = new Point(0, 0);
var totalDist = 0;
for (let i = 0; i < points.length; i++) {
  totalDist += points[i].distanceTo(origin);
}

// --- Inheritance via prototype chain ---
function Point3D(x, y, z) {
  Point.call(this, x, y);
  this.z = z;
}
Point3D.prototype = Object.create(Point.prototype);
Point3D.prototype.constructor = Point3D;
Point3D.prototype.distanceTo = function(other) {
  let dx = this.x - other.x;
  let dy = this.y - other.y;
  let dz = this.z - (other.z || 0);
  return Math.sqrt(dx * dx + dy * dy + dz * dz);
};

var points3d = [];
for (let i = 0; i < 3000; i++) {
  points3d.push(new Point3D(i, i, i));
}
if (points3d.length !== 3000) throw new Error("inherit: expected 3000, got " + points3d.length);

// --- Getter/setter via Object.defineProperty ---
function Temperature(celsius) {
  this._celsius = celsius;
}
Object.defineProperty(Temperature.prototype, "fahrenheit", {
  get: function() {
    return this._celsius * 9 / 5 + 32;
  },
  set: function(f) {
    this._celsius = (f - 32) * 5 / 9;
  },
});

var temps = [];
for (let i = 0; i < 3000; i++) {
  let t = new Temperature(i % 100);
  temps.push(t.fahrenheit);
}
