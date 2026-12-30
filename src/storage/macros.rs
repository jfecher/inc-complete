/// Helper macro to define an intermediate computation type.
/// This will implement `Computation`, and `Run`.
///
/// This macro supports multiple `Storage` types used, separated by `|`,
/// in case your program uses multiple databases with differing storage types.
///
/// Signature:
/// `define_intermediate!(computation_id, ComputationType -> OutputType, StorageType ( | MoreStorageTypes)*, run_function)`
///
/// Example usage:
/// ```
/// # use inc_complete::{ define_intermediate, define_input, storage::SingletonStorage, impl_storage, DbHandle };
/// # struct MyStorageType { input: SingletonStorage<MyInput>, double: SingletonStorage<Double>, more: SingletonStorage<More> }
/// # #[derive(Debug, Clone)]
/// # struct MyInput;
/// # define_input!(0, MyInput -> i32, MyStorageType);
/// # impl_storage!(MyStorageType, input:MyInput, double:Double, more:More,);
/// ##[derive(Debug, Clone)]
/// struct Double;
/// ##[derive(Debug, Clone)]
/// struct More;
///
/// // Define `Double` as a computation with id 1 and the given run function which returns an `i32`
/// // to be used with a `Db<MyStorageType>` or `DbHandle<MyStorageType>`.
/// // The type annotations on the closure are unnecessary.
/// // We also may provide an existing function instead of a closure.
/// define_intermediate!(1, Double -> i32, MyStorageType, |_: &Double, db: &DbHandle<MyStorageType>| {
///     db.get(MyInput) * 2
/// });
///
/// // It is also possible to signal that the value always changes with the assume_changed keyword.
/// // Doing so let's us avoid expensive `Eq` checks on large values which are expected to change whenever their inputs do anyway:
/// define_intermediate!(2, assume_changed More -> i32, MyStorageType, |_, db: &DbHandle<MyStorageType>| {
///     db.get(Double) + 1
/// });
/// ```
#[macro_export]
macro_rules! define_intermediate {
    ( $id:tt, $type_name:ident -> $output_type:ty, $( $storage_type:ty )|+, $run_function:expr) => {
        define_intermediate!(@ $id, $type_name -> $output_type, false, $( $storage_type )|+, $run_function);
    };
    ( $id:tt, assume_changed $type_name:ident -> $output_type:ty, $( $storage_type:ty )|+, $run_function:expr) => {
        define_intermediate!(@ $id, $type_name -> $output_type, true, $( $storage_type )|+, $run_function);
    };
    (@ $id:tt, $type_name:ident -> $output_type:ty, $assume_changed:expr, $( $storage_type:ty )|+, $run_function:expr) => {
        impl $crate::Computation for $type_name {
            type Output = $output_type;
            const ASSUME_CHANGED: bool = $assume_changed;

            fn computation_id() -> u32 {
                $id
            }
        }

        impl $type_name {
            #[allow(unused)]
            pub fn get(self, db: &impl $crate::DbGet<$type_name>) -> $output_type {
                db.get(self)
            }
        }

        $(
        impl $crate::Run<$storage_type> for $type_name {
            fn run(&self, db: &$crate::DbHandle<$storage_type>) -> $output_type {
                // The type annotation here makes it so that users don't have to annotate
                // the arguments of `run_function`.
                let f: fn(&Self, &$crate::DbHandle<$storage_type>) -> $output_type =
                    $run_function;
                f(self, db)
            }
        }
        )+
    };
}

/// Helper macro to define an input computation type.
/// This will implement `Computation` and `Run`.
/// Note that the `Run` implementation will panic by default with a message that
/// `update_input` should have been called beforehand.
///
/// This macro supports multiple `Storage` types used, separated by `|`,
/// in case your program uses multiple databases with differing storage types.
///
/// Signature:
/// `define_input!(computation_id, ComputationType -> OutputType, StorageType ( | MoreStorageTypes)* )`
///
/// Example usage:
/// ```
/// # use inc_complete::{ define_intermediate, define_input, storage::SingletonStorage, impl_storage, DbHandle };
/// # struct MyStorageType { input: SingletonStorage<MyInput>, double: SingletonStorage<Double> }
/// # impl_storage!(MyStorageType, input:MyInput,double:Double,);
/// # #[derive(Debug, Clone)]
/// # struct Double;
/// # define_intermediate!(1, Double -> i32, MyStorageType, |_: &Double, db: &DbHandle<MyStorageType>| {
/// #     db.get(MyInput) * 2
/// # });
/// ##[derive(Debug, Clone)]
/// struct MyInput;
///
/// // Define `MyInput` as an input computation with id 0 and an `i32` value
/// // which can be used with a `Db<MyStorageType>`.
/// define_input!(0, MyInput -> i32, MyStorageType);
/// ```
#[macro_export]
macro_rules! define_input {
    ( $id:tt, $type_name:ident -> $output_type:ty, $( $storage_type:ty )|+ ) => {
        define_input!(@ $id, $type_name -> $output_type, false, $( $storage_type )|+);
    };
    ( $id:tt, assume_changed $type_name:ident -> $output_type:ty, $( $storage_type:ty )|+ ) => {
        define_input!(@ $id, $type_name -> $output_type, true, $( $storage_type )|+);
    };
    (@ $id:tt, $type_name:ident -> $output_type:ty, $assume_changed:expr, $( $storage_type:ty )|+ ) => {
        impl $crate::Computation for $type_name {
            type Output = $output_type;
            const ASSUME_CHANGED: bool = $assume_changed;

            fn computation_id() -> u32 {
                $id
            }
        }

        impl $type_name {
            #[allow(unused)]
            pub fn get(self, db: &impl $crate::DbGet<$type_name>) -> $output_type {
                db.get(self)
            }

            #[allow(unused)]
            pub fn set<S>(self, db: &mut $crate::Db<S>, value: $output_type) where S: $crate::Storage + $crate::StorageFor<$type_name> {
                db.update_input(self, value);
            }
        }

        $(
        impl $crate::Run<$storage_type> for $type_name {
            fn run(&self, _: &$crate::DbHandle<$storage_type>) -> $output_type {
                panic!("Attempted to call `run` function on input {}, did you forget to call `update_input`?",
                    stringify!($type_name))
            }
        }
        )+
    };
}

/// Implements `Storage` for a struct type. This enables the given struct type `S` to be used
/// as a generic on `Db<S>` to store _all_ computations cached by the program.
///
/// This will also create forwarding impls for `StorageFor<ComputationType>` for each field,
/// computation type pair used.
///
/// Example usage:
/// ```
/// use inc_complete::{ impl_storage, define_input, define_intermediate };
/// use inc_complete::storage::{ SingletonStorage, HashMapStorage };
/// use inc_complete::accumulate::{ Accumulator, Accumulate };
///
/// ##[derive(Default)]
/// struct MyStorage {
///     foos: SingletonStorage<Foo>,
///     bars: HashMapStorage<Bar>,
///     logs: Accumulator<Log>,
/// }
///
/// impl_storage!(MyStorage,
///     foos: Foo,
///     bars: Bar,
///     @accumulators {
///         logs: Log,
///     }
/// );
///
/// // Each input & intermediate computation should implement Debug & Clone
/// ##[derive(Debug, Clone)]
/// struct Foo;
/// define_input!(0, Foo -> usize, MyStorage);
///
/// // HashMapStorage requires Eq and Hash
/// ##[derive(Debug, Clone, PartialEq, Eq, Hash)]
/// struct Bar(std::rc::Rc<String>);
/// define_intermediate!(1, Bar -> usize, MyStorage, |bar, db| {
///     bar.0.len() + db.get(Foo)
/// });
///
/// // Accumulated values need to derive Eq, Clone, and Debug
/// #[derive(Debug, PartialEq, Eq, Clone)]
/// struct Log;
/// ```
///
/// Note that using this macro requires each computation type to implement `Clone`.
#[macro_export]
macro_rules! impl_storage {
    ($typ:ty, $( $field:ident : $computation_type:ty, )* $(@accumulators { $($acc_field:ident : $acc_type:ty, )* })?  ) => {
        impl $crate::Storage for $typ {
            fn output_is_unset(&self, cell: $crate::Cell, computation_id: u32) -> bool {
                use $crate::StorageFor;
                match computation_id {
                    $(
                        x if x == <$computation_type as $crate::Computation>::computation_id() => {
                            !self.$field.has_output(cell)
                        },
                    )*
                    id => panic!("Unknown computation id: {id}"),
                }
            }
            $crate::run_computation!( $($field: $computation_type),* );

            fn gc(&mut self, used_cells: &$crate::CellSet) {
                use $crate::StorageFor;
                $(
                    self.$field.gc(&used_cells);
                )*
            }

            fn input_debug_string(&self, db: &$crate::Db<Self>, cell: $crate::Cell) -> String {
                use $crate::StorageFor;
                $(
                    if let Some(input) = self.$field.try_get_input(cell) {
                        return format!("{:?}", $crate::debug_with_db(&input, db));
                    }
                )*

                panic!("inc-complete internal error: input_debug_string: {cell:?} not found")
            }

            fn clear_accumulated_for_cell(&self, _cell: $crate::Cell) {
                $( $(
                    self.$acc_field.clear(_cell);
                )* )?
            }
        }

        $(
        impl $crate::StorageFor<$computation_type> for $typ {
            fn get_cell_for_computation(&self, key: &$computation_type) -> Option<$crate::Cell> {
                self.$field.get_cell_for_computation(key)
            }

            fn insert_new_cell(&self, cell: $crate::Cell, key: $computation_type) {
                self.$field.insert_new_cell(cell, key)
            }

            fn get_or_insert_cell(&self, key: $computation_type, new_cell: impl FnOnce() -> $crate::Cell) -> $crate::Cell {
                self.$field.get_or_insert_cell(key, new_cell)
            }

            fn try_get_input(&self, cell: $crate::Cell) -> Option<$computation_type> {
                self.$field.try_get_input(cell)
            }

            fn get_output(&self, cell: $crate::Cell) -> Option<<$computation_type as $crate::Computation>::Output> {
                self.$field.get_output(cell)
            }

            fn has_output(&self, cell: $crate::Cell) -> bool {
                self.$field.has_output(cell)
            }

            fn update_output(&self, cell: $crate::Cell, new_value: <$computation_type as $crate::Computation>::Output) -> bool {
                self.$field.update_output(cell, new_value)
            }

            fn gc(&mut self, used_cells: &$crate::CellSet) {
                self.$field.gc(used_cells);
            }
        })*

        $($(
        impl $crate::accumulate::Accumulate<$acc_type> for $typ {
            fn accumulate(&self, cell: $crate::Cell, item: $acc_type) {
                self.$acc_field.accumulate(cell, item)
            }

            fn get_accumulated<Items>(&self, cell: $crate::Cell) -> Items
                where Items: FromIterator<$acc_type>
            {
                self.$acc_field.get_accumulated(cell)
            }

            fn extend_accumulated<Items>(&self, cells: &$crate::CellSet, items: &mut Items)
            where
                Items: Extend<$acc_type>,
            {
                self.$acc_field.extend_accumulated(cells, items)
            }
        }
        )*)?
    };
}

#[doc(hidden)]
#[macro_export]
macro_rules! run_computation {
    ( $($field:ident: $computation_type:ty),* ) => {
        fn run_computation(db: &$crate::DbHandle<Self>, cell: $crate::Cell, computation_id: u32) -> bool {
            use $crate::{ StorageFor, Run };
            match computation_id {
                $(
                    x if x == <$computation_type as $crate::Computation>::computation_id() => {
                        let new_value = db.storage().$field.get_input(cell).run(db);
                        db.storage().$field.update_output(cell, new_value)
                    }
                )*
                id => panic!("Unknown computation id: {id}"),
            }
        }
    }
}
