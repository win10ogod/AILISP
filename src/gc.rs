// ─── AILISP Garbage Collector ────────────────────────────────────────────────
// A precise stop-the-world mark-and-sweep collector.
//
// Every heap-allocated `Value` is wrapped in a `GcObj` and tracked by the
// `GcHeap`.  The interpreter calls `gc.alloc(value)` to obtain a `GcRef`,
// which is a thin wrapper around an index into the heap's object store.
//
// Collection is triggered when the number of live objects exceeds a
// configurable threshold.  During collection every root is marked, then
// unmarked objects are swept (dropped).

use std::cell::RefCell;
use std::collections::HashMap;
use std::sync::mpsc;

// ── GcRef ───────────────────────────────────────────────────────────────────

/// A lightweight handle into the GC heap.  Cheap to clone.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct GcRef(pub usize);

// ── Value ───────────────────────────────────────────────────────────────────

/// Runtime values.
#[derive(Debug, Clone)]
pub enum Value {
    Int(i64),
    Float(f64),
    Bool(bool),
    Str(String),
    Unit,
    List(Vec<GcRef>),
    Symbol(String),

    /// A user-defined or built-in function closure.
    Closure {
        params: Vec<String>,
        body: Vec<crate::ast::Expr>,
        env: GcRef, // points to Value::Env
    },

    /// A built-in function implemented in Rust.
    Builtin(String, fn(&mut crate::interpreter::Interpreter, &[GcRef]) -> Result<GcRef, String>),

    /// An environment frame (scope).
    Env {
        bindings: HashMap<String, GcRef>,
        parent: Option<GcRef>,
    },

    /// A bounded channel.
    Channel(ChannelHandle),

    /// Vec collection
    Vec(RefCell<Vec<GcRef>>),

    /// Map collection (Str -> Int for v1)
    Map(RefCell<HashMap<String, GcRef>>),
}

impl Value {
    pub fn type_name(&self) -> &'static str {
        match self {
            Value::Int(_) => "Int",
            Value::Float(_) => "Float",
            Value::Bool(_) => "Bool",
            Value::Str(_) => "Str",
            Value::Unit => "Unit",
            Value::List(_) => "List",
            Value::Symbol(_) => "Symbol",
            Value::Closure { .. } => "Fn",
            Value::Builtin(_, _) => "Builtin",
            Value::Env { .. } => "Env",
            Value::Channel(_) => "Chan",
            Value::Vec(_) => "Vec",
            Value::Map(_) => "Map",
        }
    }
}

// ── Channel handle ──────────────────────────────────────────────────────────

/// Serialized value for cross-thread transfer.
#[derive(Debug, Clone)]
pub enum SerializedValue {
    Int(i64),
    Float(f64),
    Bool(bool),
    Str(String),
    Unit,
}

#[derive(Debug, Clone)]
pub struct ChannelHandle {
    pub sender: mpsc::Sender<SerializedValue>,
    pub receiver: std::sync::Arc<std::sync::Mutex<mpsc::Receiver<SerializedValue>>>,
}

// ── GC Object ───────────────────────────────────────────────────────────────

#[derive(Debug)]
struct GcObj {
    value: Value,
    marked: bool,
}

// ── GC Heap ─────────────────────────────────────────────────────────────────

pub struct GcHeap {
    objects: Vec<Option<GcObj>>,
    free_list: Vec<usize>,
    threshold: usize,
}

impl GcHeap {
    pub fn new() -> Self {
        GcHeap {
            objects: Vec::new(),
            free_list: Vec::new(),
            threshold: 256,
        }
    }

    /// Allocate a value on the heap and return a reference.
    pub fn alloc(&mut self, value: Value) -> GcRef {
        let obj = GcObj {
            value,
            marked: false,
        };
        if let Some(idx) = self.free_list.pop() {
            self.objects[idx] = Some(obj);
            GcRef(idx)
        } else {
            let idx = self.objects.len();
            self.objects.push(Some(obj));
            GcRef(idx)
        }
    }

    /// Read a value by reference.
    pub fn get(&self, r: GcRef) -> &Value {
        self.objects[r.0]
            .as_ref()
            .map(|o| &o.value)
            .expect("GC: dangling reference")
    }

    /// Mutably access a value by reference.
    pub fn get_mut(&mut self, r: GcRef) -> &mut Value {
        self.objects[r.0]
            .as_mut()
            .map(|o| &mut o.value)
            .expect("GC: dangling reference (mut)")
    }

    /// Number of live objects.
    pub fn live_count(&self) -> usize {
        self.objects.iter().filter(|o| o.is_some()).count()
    }

    /// Check if collection should run.
    pub fn should_collect(&self) -> bool {
        self.live_count() >= self.threshold
    }

    /// Run a full mark-and-sweep cycle given a set of root references.
    pub fn collect(&mut self, roots: &[GcRef]) {
        // 1. Clear all marks
        for obj in self.objects.iter_mut().flatten() {
            obj.marked = false;
        }
        // 2. Mark from roots
        let mut worklist: Vec<GcRef> = roots.to_vec();
        while let Some(r) = worklist.pop() {
            if let Some(obj) = &mut self.objects[r.0] {
                if obj.marked {
                    continue;
                }
                obj.marked = true;
                // Trace children
                match &obj.value {
                    Value::List(elems) => {
                        worklist.extend(elems.iter());
                    }
                    Value::Closure { env, .. } => {
                        worklist.push(*env);
                    }
                    Value::Env { bindings, parent } => {
                        worklist.extend(bindings.values());
                        if let Some(p) = parent {
                            worklist.push(*p);
                        }
                    }
                    Value::Vec(rc) => {
                        worklist.extend(rc.borrow().iter());
                    }
                    Value::Map(rc) => {
                        worklist.extend(rc.borrow().values());
                    }
                    _ => {}
                }
            }
        }
        // 3. Sweep unmarked
        for i in 0..self.objects.len() {
            if let Some(obj) = &self.objects[i] {
                if !obj.marked {
                    self.objects[i] = None;
                    self.free_list.push(i);
                }
            }
        }
        // 4. Grow threshold
        self.threshold = (self.live_count() * 2).max(256);
    }
}

impl std::fmt::Debug for GcHeap {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "GcHeap {{ live: {}, capacity: {} }}",
            self.live_count(),
            self.objects.len()
        )
    }
}
