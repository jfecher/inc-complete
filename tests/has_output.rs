// Checking whether a cached output is still valid should not clone it
use inc_complete::{
    Db, DbHandle, Input, Storage, define_input, define_intermediate, intermediate,
    storage::{HashMapStorage, SingletonStorage},
};
use std::sync::atomic::{AtomicUsize, Ordering};

static CLONES: AtomicUsize = AtomicUsize::new(0);

#[derive(Debug, PartialEq, Eq)]
struct Counted(i32);

impl Clone for Counted {
    fn clone(&self) -> Self {
        CLONES.fetch_add(1, Ordering::SeqCst);
        Counted(self.0)
    }
}

#[derive(Debug, Clone, Input)]
#[inc_complete(id = 0, output = i32, storage = TestStorage)]
struct Number;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct IsPositive;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Description;

#[derive(Debug, Clone)]
struct Summary;

#[derive(Default, Storage)]
struct TestStorage {
    number: SingletonStorage<Number>,
    is_positive: HashMapStorage<IsPositive>,
    description: HashMapStorage<Description>,
    summary: SingletonStorage<Summary>,
}

#[intermediate(id = 1)]
fn is_positive(_: &IsPositive, db: &DbHandle<TestStorage>) -> bool {
    db.get(Number) > 0
}

#[intermediate(id = 2)]
fn description(_: &Description, db: &DbHandle<TestStorage>) -> Counted {
    Counted(if db.get(IsPositive) { 1 } else { -1 })
}

#[intermediate(id = 3)]
fn summary(_: &Summary, db: &DbHandle<TestStorage>) -> Counted {
    Counted(db.get(Description).0 * 10)
}

#[test]
fn staleness_checks_do_not_clone_outputs() {
    let mut db = Db::<TestStorage>::new();

    db.update_input(Number, 1);
    assert_eq!(db.get(Summary), Counted(10));

    // One clone for `Summary`'s read of `Description`, and one for our read of `Summary`
    assert_eq!(CLONES.swap(0, Ordering::SeqCst), 2);

    // `IsPositive` is re-run but is unchanged, so both cached outputs are only checked
    db.update_input(Number, 2);
    assert_eq!(db.get(Summary), Counted(10));
    assert_eq!(CLONES.swap(0, Ordering::SeqCst), 1);
}
