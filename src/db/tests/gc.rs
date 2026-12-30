use crate::{StorageFor, define_input, define_intermediate, impl_storage};

use crate::storage::{HashMapStorage, TreeIndexStorage};

#[derive(Debug, Clone, PartialEq, Eq, Ord, PartialOrd)]
struct Output(i32);

#[derive(Debug, Clone, Hash, PartialEq, Eq)]
struct Input(i32);

#[derive(Default)]
struct MyData {
    input: HashMapStorage<Input>,
    output: TreeIndexStorage<Output>,
}

impl_storage!(MyData,
    input: Input,
    output: Output,
);

define_input!(0, Input -> i64, MyData);
define_intermediate!(1, Output -> i64, MyData, |ctx, db| {
    db.get(Input(ctx.0)) * 2
});

use crate::Db;

#[test]
fn reachable_cells_follow_dependencies() {
    let mut db = Db::<MyData>::new();
    db.update_input(Input(0), 1);
    db.update_input(Input(1), 2);
    db.get(Output(0));

    let input_cell = |db: &Db<MyData>, input| {
        let cell = db.storage().input.get_cell_for_computation(&Input(input));
        cell.unwrap()
    };
    let output = db.storage().output.get_cell_for_computation(&Output(0));

    let cells = db.reachable_cells(Output(0));
    let expected = [input_cell(&db, 0), output.unwrap()];
    assert_eq!(cells.iter().collect::<Vec<_>>(), expected);
    assert!(!cells.contains(input_cell(&db, 1)));

    // A computation which has not run yet is run first
    let cells = db.reachable_cells(Output(1));
    assert!(cells.contains(input_cell(&db, 1)));
    assert!(!cells.contains(input_cell(&db, 0)));
    assert_eq!(cells.iter().count(), 2);
}

#[test]
fn proper_collection() {
    let mut db = Db::<MyData>::new();
    let to_delete = 0;
    let to_keep = 1;

    db.update_input(Input(to_delete), 1000);
    db.get(Output(to_delete));

    db.update_input(Input(to_keep), 3);
    db.get(Output(to_keep));

    db.gc(db.version());

    // Assert these have been tossed
    assert!(
        db.storage()
            .input
            .get_cell_for_computation(&Input(to_delete))
            .is_none()
    );
    assert!(
        db.storage()
            .output
            .get_cell_for_computation(&Output(to_delete))
            .is_none()
    );

    // Assert these still exist
    assert!(
        db.storage()
            .input
            .get_cell_for_computation(&Input(to_keep))
            .is_some()
    );
    assert!(
        db.storage()
            .output
            .get_cell_for_computation(&Output(to_keep))
            .is_some()
    );
}
