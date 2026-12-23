use std::{cell::RefCell, rc::Rc};

use dsl::{
    Error, RuntimePrimType, RustNativeObject, SymbolicGraph,
    runtime::{Runtime, RuntimeFunc},
};

macro_rules! generate_tests {
    ($generator:ident) => {
        $generator! { boolean_and }
        $generator! { boolean_not }
        $generator! { boolean_or }
        $generator! { collect_integers_into_vector }
        $generator! { collect_into_vec_of_vecs }
        $generator! { collect_two_vectors_of_integers }
        $generator! { collect_vector_of_rust_native_objects }
        $generator! { collecting_into_vector }
        $generator! { conditional_with_unchanged_native_obj_in_else_branch }
        $generator! { eval_comparisons }
        $generator! { eval_conditional_reduction }
        $generator! { eval_conditional_reduction_with_no_change_in_else_branch }
        $generator! { eval_conditional_reduction_with_no_change_in_if_branch }
        $generator! { eval_div_mul_mod }
        $generator! { eval_fp32_multiplication }
        $generator! { eval_function_call }
        $generator! { eval_function_call_with_unused_parameters }
        $generator! { eval_if_else }
        $generator! { eval_if_else_with_condition_as_body }
        $generator! { eval_integer_addition }
        $generator! { eval_integer_literal }
        $generator! { eval_usize_multiplication }
        $generator! { eval_i32_multiplication }
        $generator! { eval_integer_subtraction }
        $generator! { eval_iterator_chain_collect }
        $generator! { eval_iterator_collect }
        $generator! { eval_iterator_filter_collect }
        $generator! { eval_iterator_filter }
        $generator! { eval_iterator_find_map }
        $generator! { eval_iterator_find_none }
        $generator! { eval_iterator_find }
        $generator! { eval_iterator_first }
        $generator! { eval_iterator_map_collect_native_obj }
        $generator! { eval_iterator_map_collect }
        $generator! { eval_length_zero_reductions }
        $generator! { eval_map_reduce }
        $generator! { eval_native_function_call }
        $generator! { eval_nested_function_call }
        $generator! { eval_nested_integer_expression }
        $generator! { eval_nested_reductions }
        $generator! { eval_nested_reductions_with_enclosed_variables }
        $generator! { eval_nested_reductions_with_native_function_as_last_expression }
        $generator! { eval_nested_reductions_with_native_function }
        $generator! { multiple_functions_in_one_vm }
        $generator! { native_function_call_accepting_native_option }
        $generator! { native_function_call_accepting_prim_option }
        $generator! { other_functions_do_not_impact_performance }
        $generator! { parse_and_eval_native_function_call }
        $generator! { pass_str_reference_to_native_function }
        $generator! { pass_string_object_to_native_function }
        $generator! { reduce_integers_into_constant_value }
        $generator! { reduce_into_vec_of_vecs, ignore="Known failing test" }
        $generator! { reduce_with_extent_none }
        $generator! { reduction_with_enclosed_variable_from_inlined_function }
        $generator! { reduction_with_identical_subexpr_in_condition_and_branch }
        $generator! { reduction_with_last_usage_of_var }
        $generator! { reduction_with_closure }
        $generator! { reduction_with_none_check_in_map }
        $generator! { reduction_with_numeric_conditional_in_map }
        $generator! { sum_of_integers_in_native_function_mutating_arg }
        $generator! { sum_of_integers_in_native_function_returning_value }
        $generator! { sum_of_integers_in_vm_function }
        $generator! { use_global_var_from_multiple_public_functions }
        $generator! { use_same_reduction_function_in_multiple_locations }
        $generator! {
            lazy_static_evaluated_at_most_once,
            ignore_int="Not implemented",
        }
        $generator! {
            lazy_static_only_evaluated_when_used,
            ignore_int="Not implemented",
        }
        $generator! { prim_argument, ignore_int="Not implemented" }
        $generator! { native_argument, ignore_int="Not implemented" }
        $generator! { bitwise_and }
        $generator! { bitwise_or }
        $generator! {
            conditional_using_bitwise_and,
            ignore_int="Not implemented",
        }
    };
}
pub(crate) use generate_tests;

pub trait Build: Sized {
    type Output: Runtime<Error = Self::Error>;
    type Error;
    fn build(&mut self, graph: &SymbolicGraph) -> Result<Self::Output, Error>;
}

impl<Func, R, E> Build for Func
where
    Func: FnMut(&SymbolicGraph) -> Result<R, Error>,
    Error: From<E>,
    R: Runtime<Error = E>,
{
    type Output = R;
    type Error = E;
    fn build(&mut self, graph: &SymbolicGraph) -> Result<Self::Output, Error> {
        Ok(self(graph)?)
    }
}

pub fn eval_integer_literal(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();
    let func = graph.function_def(vec![], 42.into());
    graph.name(func, "main")?;
    graph.mark_extern_func(func)?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    assert_eq!(result, 42);
    Ok(())
}

pub fn eval_integer_addition(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();
    let sum = graph.add(5, 7);
    let func = graph.function_def(vec![], sum);
    graph.name(func, "main")?;
    graph.mark_extern_func(func)?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, 5 + 7);
    Ok(())
}

pub fn eval_integer_subtraction(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();
    let sum = graph.sub(7, 5);
    let func = graph.function_def(vec![], sum);
    graph.name(func, "main")?;
    graph.mark_extern_func(func)?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, 7 - 5);
    Ok(())
}

pub fn eval_usize_multiplication(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();
    let prod = graph.mul(5usize, 7usize);
    let func = graph.function_def(vec![], prod);
    graph.name(func, "main")?;
    graph.mark_extern_func(func)?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, 5 * 7);
    Ok(())
}

pub fn eval_i32_multiplication(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();
    let prod = graph.mul(5i32, -7i32);
    let func = graph.function_def(vec![], prod);
    graph.name(func, "main")?;
    graph.mark_extern_func(func)?;

    let vm = builder.build(&graph)?;
    let result: i32 = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, 5 * -7);
    Ok(())
}

pub fn eval_fp32_multiplication(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();
    let lhs = graph.prim_cast(5, RuntimePrimType::F32);
    let rhs = graph.prim_cast(7, RuntimePrimType::F32);
    let prod = graph.mul(lhs, rhs);
    let div = graph.div(prod, 2usize);
    let func = graph.function_def(vec![], div);
    graph.name(func, "main")?;
    graph.mark_extern_func(func)?;

    let vm = builder.build(&graph)?;
    let result: f32 = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, (5.0 * 7.0) / 2.0);
    Ok(())
}

pub fn eval_nested_integer_expression(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();
    let lhs = graph.add(2usize, 3usize);
    let rhs = graph.add(5usize, 7usize);
    let prod = graph.mul(lhs, rhs);
    let func = graph.function_def(vec![], prod);
    graph.name(func, "main")?;
    graph.mark_extern_func(func)?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, (2 + 3) * (5 + 7));
    Ok(())
}

pub fn eval_function_call(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let lhs = graph.function_arg(RuntimePrimType::NativeUInt);
    graph.name(lhs, "lhs")?;
    let rhs = graph.function_arg(RuntimePrimType::NativeUInt);
    graph.name(rhs, "rhs")?;
    let prod = graph.mul(lhs, rhs);
    let multiply = graph.function_def(vec![lhs, rhs], prod);
    graph.name(multiply, "multiply")?;

    let lhs = graph.add(3usize, 5usize);
    let rhs = graph.add(7usize, 11usize);
    let call = graph.function_call(multiply, vec![lhs, rhs]);

    let main = graph.function_def(vec![], call);
    graph.name(main, "main")?;
    graph.mark_extern_func(main)?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, (3 + 5) * (7 + 11));
    Ok(())
}

pub fn eval_function_call_with_unused_parameters(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            let i = 10;
            fn func(j: usize) {
                i
            }
            func(42)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, 10);
    Ok(())
}

pub fn eval_native_function_call(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let func = graph.native_function(|a: usize, b: usize| a * b);

    let lhs = graph.add(3usize, 5usize);
    let rhs = graph.add(7usize, 11usize);
    let call = graph.function_call(func, vec![lhs, rhs]);
    let output = graph.add(call, 13usize);

    let main = graph.function_def(vec![], output);
    graph.name(main, "main")?;
    graph.mark_extern_func(main)?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, (3 + 5) * (7 + 11) + 13);
    Ok(())
}

pub fn eval_nested_function_call(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        fn func_outer(arg_outer: usize) {
            fn func_inner(arg_inner: usize) {
                let sum = arg_outer + arg_inner;
                let res_inner = sum*10;
                res_inner
            }
            let res_outer = func_inner(1000);
            res_outer
        }
        pub fn main() {
            let res_main = func_outer(42);
            res_main
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    let expected = (42 + 1000) * 10;

    assert_eq!(result, expected);
    Ok(())
}

pub fn parse_and_eval_native_function_call(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let func = graph.native_function(|a: usize, b: usize| a * b);
    graph.name(func, "func")?;

    graph.parse(stringify! {
        pub fn main() { func(3+5, 7+11) + 13 }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, (3 + 5) * (7 + 11) + 13);
    Ok(())
}

pub fn native_function_call_accepting_prim_option(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let func = graph.native_function(|opt_value: Option<usize>| {
        if let Some(value) = opt_value {
            value * value
        } else {
            100
        }
    });
    graph.name(func, "func")?;

    graph.parse(stringify! {
        pub fn main() {
            func(None) + func(3)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, 109);
    Ok(())
}

pub fn native_function_call_accepting_native_option(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    #[derive(RustNativeObject, PartialEq, Debug)]
    struct RustObj(usize, usize);

    let new_obj = graph.native_function(|a: usize, b: usize| RustObj(a, b));
    graph.name(new_obj, "new_obj")?;

    let func = graph.native_function(|opt_obj: Option<&RustObj>| {
        opt_obj.map(|obj| obj.0 + obj.1).unwrap_or(42)
    });
    graph.name(func, "func")?;

    graph.parse(stringify! {
        pub fn main() {
            func(None) + func(new_obj(5,10))
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = 42 + 5 + 10;

    assert_eq!(result, expected);
    Ok(())
}

pub fn collecting_into_vector(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let init_vector = graph.native_function(Vec::<usize>::new);
    graph.name(init_vector, "init_vector")?;

    let push_vector =
        graph.native_function(|vec: &mut Vec<usize>, element: usize| {
            vec.push(element);
        });
    graph.name(push_vector, "push_vector")?;

    graph.parse(stringify! {
        pub fn main() {
           let vec = init_vector();
           let vec = push_vector(vec, 1);
           let vec = push_vector(vec, 2);
           let vec = push_vector(vec, 3);
           vec
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;
    let vec = results
        .get_any(0)?
        .unwrap()
        .downcast_ref::<Vec<usize>>()
        .unwrap();
    assert_eq!(vec, &vec![1, 2, 3]);
    Ok(())
}

pub fn sum_of_integers_in_vm_function(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();
    graph.parse(stringify! {
        pub fn main() {
            (0..42)
               .reduce(0, |a: usize, b:usize| { a+b })
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, 42 * 41 / 2);
    Ok(())
}

pub fn reduce_integers_into_constant_value(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();
    graph.parse(stringify! {
        pub fn main() {
            (0..42)
               .reduce(0, |a: usize, b:usize| { 123 })
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, 123);
    Ok(())
}

pub fn sum_of_integers_in_native_function_returning_value(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let reduction = graph.native_function(|a: usize, b: usize| a + b);
    graph.name(reduction, "reduction")?;

    graph.parse(stringify! {
        pub fn main() {
            (0..42).reduce(0, reduction)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, 42 * 41 / 2);
    Ok(())
}

pub fn sum_of_integers_in_native_function_mutating_arg(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let reduction = graph.native_function(|a: &mut usize, b: usize| {
        *a += b;
    });
    graph.name(reduction, "reduction")?;

    graph.parse(stringify! {
        pub fn main() {
            (0..42).reduce(0, reduction)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    assert_eq!(result, 42 * 41 / 2);
    Ok(())
}

pub fn collect_integers_into_vector(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let init_vector = graph.native_function(Vec::<usize>::new);
    graph.name(init_vector, "init_vector")?;

    let push_vector =
        graph.native_function(|vec: &mut Vec<usize>, element: usize| {
            vec.push(element);
        });
    graph.name(push_vector, "push_vector")?;

    graph.parse(stringify! {
        pub fn main() {
            (0..5).reduce(
                init_vector(),
                |arr, i: usize| { push_vector(arr, i*i) }
            )
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;
    let vec = results
        .get_any(0)?
        .unwrap()
        .downcast_ref::<Vec<usize>>()
        .unwrap();
    assert_eq!(vec, &vec![0, 1, 4, 9, 16]);
    Ok(())
}

pub fn collect_two_vectors_of_integers(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let init_vector = graph.native_function(Vec::<usize>::new);
    graph.name(init_vector, "init_vector")?;

    let push_vector =
        graph.native_function(|vec: &mut Vec<usize>, element: usize| {
            vec.push(element);
        });
    graph.name(push_vector, "push_vector")?;

    graph.parse(stringify! {
        pub fn main() {
                let a = (0..5).reduce(
                    init_vector(),
                    |arr, i: usize| { push_vector(arr, i) }
                );
                let b = (0..5).reduce(
                    init_vector(),
                    |arr, i: usize| { push_vector(arr, i*i) }
                );
                (a,b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;

    assert_eq!(results.len(), 2);
    let vec_a = results
        .get_any(0)?
        .unwrap()
        .downcast_ref::<Vec<usize>>()
        .unwrap();
    let vec_b = results
        .get_any(1)?
        .unwrap()
        .downcast_ref::<Vec<usize>>()
        .unwrap();
    assert_eq!(vec_a, &vec![0, 1, 2, 3, 4]);
    assert_eq!(vec_b, &vec![0, 1, 4, 9, 16]);
    Ok(())
}

pub fn collect_vector_of_rust_native_objects(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    #[derive(Debug, Clone, PartialEq, RustNativeObject)]
    struct MyObj(usize, usize);

    let make_obj = graph.native_function(|a: usize, b: usize| MyObj(a, b));
    graph.name(make_obj, "make_obj")?;

    let init_vector = graph.native_function(Vec::<MyObj>::new);
    graph.name(init_vector, "init_vector")?;

    let push_vector =
        graph.native_function(|vec: &mut Vec<MyObj>, element: &MyObj| {
            vec.push(element.clone());
        });
    graph.name(push_vector, "push_vector")?;

    graph.parse(stringify! {
        pub fn main() {
            (0..5).reduce(
                init_vector(),
                |arr, i: usize| {
                     let obj = make_obj(i, i*i);
                     push_vector(arr, obj)
                }
            )
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;
    let vec = results
        .get_any(0)?
        .unwrap()
        .downcast_ref::<Vec<MyObj>>()
        .unwrap();
    assert_eq!(
        vec,
        &vec![
            MyObj(0, 0),
            MyObj(1, 1),
            MyObj(2, 4),
            MyObj(3, 9),
            MyObj(4, 16),
        ]
    );
    Ok(())
}

pub fn eval_length_zero_reductions(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..0).reduce(0, |a: usize, b: usize| {a+b+1})
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = 0;

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_nested_reductions(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        fn outer_reduction(a:usize, b:usize) {
            fn inner_reduction(c: usize,d: usize) {
                c + d + b
            }
            a + (0..b).reduce(0, inner_reduction)
        }
        pub fn main() {
            (0..10).reduce(0, outer_reduction)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = {
        let mut outer_sum = 0;
        for i in 0..10 {
            let mut inner_sum = 0;
            for j in 0..i {
                inner_sum += i + j;
            }
            outer_sum += inner_sum;
        }
        outer_sum
    };

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_nested_reductions_with_enclosed_variables(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        fn outer_reduction(a:usize, b:usize) {
            let b2 = b*2;
            fn inner_reduction(c: usize,d: usize) {
                if d%2 == 0 {
                    let sum = c;
                    let sum = sum + b2;
                    let sum = sum + b2;
                    sum
                } else {
                    let sum = c;
                    let d2 = d*2;
                    let sum = sum + d2;
                    let sum = sum + d2;
                    sum
                }
            }
            a + (0..b).reduce(0, inner_reduction)
        }
        pub fn main() {
            (0..10).reduce(0, outer_reduction)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = (0..10).fold(0, |a: usize, b: usize| {
        let b2 = b * 2;
        a + (0..b).fold(0, |c: usize, d: usize| {
            if d % 2 == 0 {
                let sum = c;
                let sum = sum + b2;

                sum + b2
            } else {
                let sum = c;
                let d2 = d * 2;
                let sum = sum + d2;

                sum + d2
            }
        })
    });

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_nested_reductions_with_native_function(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    #[derive(RustNativeObject)]
    struct Obj(usize);

    let new_obj = graph.native_function(|| Obj(0));
    graph.name(new_obj, "new_obj")?;

    let increment_obj = graph.native_function(|obj: &mut Obj, step: usize| {
        obj.0 += step;
    });
    graph.name(increment_obj, "increment_obj")?;

    let unwrap_obj = graph.native_function(|obj: &Obj| obj.0);
    graph.name(unwrap_obj, "unwrap_obj")?;

    graph.parse(stringify! {
        fn inner_reduction(obj, j:usize) {
            let j_mod_2 = j%2;
            let cond = j_mod_2 == 0;
            if cond {
                increment_obj(obj, j*j)
            } else {
                increment_obj(obj, j)
            }
        }

        fn outer_reduction(obj, i:usize) {
            let obj = increment_obj(obj, i);
            (0..i).reduce(obj, inner_reduction)
        }
        pub fn main() {
            let initial = new_obj();
            let obj = (0..10).reduce(initial, outer_reduction);
            unwrap_obj(obj)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = (0..10)
        .map(|i| {
            i + (0..i)
                .map(|j| if j % 2 == 0 { j * j } else { j })
                .sum::<usize>()
        })
        .sum::<usize>();

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_nested_reductions_with_native_function_as_last_expression(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    #[derive(RustNativeObject)]
    struct Obj(usize);

    let new_obj = graph.native_function(|| Obj(0));
    graph.name(new_obj, "new_obj")?;

    let increment_obj = graph.native_function(|obj: &mut Obj, step: usize| {
        obj.0 += step;
    });
    graph.name(increment_obj, "increment_obj")?;

    let unwrap_obj = graph.native_function(|obj: &Obj| obj.0);
    graph.name(unwrap_obj, "unwrap_obj")?;

    graph.parse(stringify! {
        fn inner_reduction(obj, j:usize) {
            let j_mod_2 = j%2;
            let cond = j_mod_2 == 0;
            let value = if cond {
                let j_squared = j*j;
                j_squared
            } else {
                j
            };
            let after_increment = increment_obj(obj, value);
            after_increment
        }

        fn outer_reduction(obj, i:usize) {
            (0..i).reduce(obj, inner_reduction)
        }
        pub fn main() {
            let initial = new_obj();
            let obj = (0..10).reduce(initial, outer_reduction);
            unwrap_obj(obj)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = (0..10)
        .flat_map(|i| 0..i)
        .map(|j| if j % 2 == 0 { j * j } else { j })
        .sum::<usize>();

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_map_reduce(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..10)
                .map(|i| i*i)
                .reduce(0, |a,b| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = (0..10).map(|i| i * i).sum();

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_if_else(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            let x = 5+5;
            let a = if true {
                x*2
            } else {
                x*3
            };
            let b = if false {
                2
            } else {
                3
            };
            a+b
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = 23;

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_if_else_with_condition_as_body(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            let cond = 5 == 5;
            let a = if cond {
                cond
            } else {
                !cond
            };
            a
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: bool = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = true;

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_comparisons(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (
                5==10,
                5!=10,
                5<10,
                5>10,
                5<=10,
                5>=10,
            )
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;

    assert_eq!(results.len(), 6);
    assert_eq!(results.get_as::<bool>(0)?, Some(5 == 10));
    assert_eq!(results.get_as::<bool>(1)?, Some(5 != 10));
    assert_eq!(results.get_as::<bool>(2)?, Some(5 < 10));
    assert_eq!(results.get_as::<bool>(3)?, Some(5 > 10));
    assert_eq!(results.get_as::<bool>(4)?, Some(5 <= 10));
    assert_eq!(results.get_as::<bool>(5)?, Some(5 >= 10));
    Ok(())
}

pub fn eval_div_mul_mod(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            let numerator = 5;
            let denominator = 3;
            let div = numerator / denominator;
            let modulo = numerator % denominator;
            let validation = div*denominator + modulo == numerator;
            (
                div,
                modulo,
                validation,
            )
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;

    assert_eq!(results.len(), 3);
    assert_eq!(results.get_as::<usize>(0)?, Some(5usize.div_euclid(3)));
    assert_eq!(results.get_as::<usize>(1)?, Some(5usize.rem_euclid(3)));
    assert_eq!(results.get_as::<bool>(2)?, Some(true));
    Ok(())
}

pub fn eval_conditional_reduction(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        fn reduction(a: usize, b:usize) {
            let condition = b%2==0;
            let c = b*10;
            if condition {
                a + 2*c
            } else {
                a + 3*c
            }
        }
        pub fn main() {
            let reduced = (0..100).reduce(0, reduction);
            reduced
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = (0..100)
        .map(|b| {
            let c = b * 10;
            if b % 2 == 0 { 2 * c } else { 3 * c }
        })
        .sum::<usize>();

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_conditional_reduction_with_no_change_in_if_branch(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        fn reduction(a: usize, b:usize) {
            let condition = b%2==0;
            if condition {
                a
            } else {
                a+b
            }
        }
        pub fn main() {
            let reduced = (0..100).reduce(0, reduction);
            reduced
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = (0..100).filter(|b| b % 2 != 0).sum::<usize>();

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_conditional_reduction_with_no_change_in_else_branch(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        fn reduction(a: usize, b:usize) {
            let condition = b%2==0;
            if condition {
                a+b
            } else {
                a
            }
        }
        pub fn main() {
            let reduced = (0..100).reduce(0, reduction);
            reduced
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = (0..100).filter(|b| b % 2 == 0).sum::<usize>();

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_iterator_filter(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..100)
                .filter(|i: usize| i%2==0)
                .map(|i: usize| i*i)
                .reduce(0, |a:usize, b:usize| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = (0..100)
        .filter(|i| i % 2 == 0)
        .map(|i| i * i)
        .sum::<usize>();

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_iterator_find(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..100)
                .find(|i: usize| i>50 && i%2==0)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = 52;

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_iterator_find_none(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..100)
                .find(|i: usize| i>200)
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;
    assert!(results[0].is_none());

    Ok(())
}

pub fn eval_iterator_find_map(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..100)
                .find_map(|i: usize| {
                    let j = i*i;
                    if j>50 && j%2==0 {
                        j
                    } else {
                        None
                    }
                })
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = 64;

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_iterator_first(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..100)
                .filter(|i: usize| i>50 && i%2==0)
                .first()
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = 52;

    assert_eq!(result, expected);
    Ok(())
}

pub fn eval_iterator_collect(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..100)
                .collect()
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;
    let vec = results
        .get_any(0)?
        .unwrap()
        .downcast_ref::<Vec<usize>>()
        .unwrap();

    let expected: Vec<usize> = (0..100).collect();

    assert_eq!(vec, &expected);
    Ok(())
}

pub fn eval_iterator_filter_collect(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..100)
                .filter(|i:usize| i%2==0)
                .collect()
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;

    let expected: Vec<usize> = (0..100).filter(|i| i % 2 == 0).collect();

    assert_eq!(results.get_obj::<Vec<usize>>(0).unwrap(), Some(&expected));
    Ok(())
}

pub fn eval_iterator_map_collect(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..100)
                .map(|i:usize| i*i)
                .collect()
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;

    let expected: Vec<usize> = (0..100).map(|i| i * i).collect();

    assert_eq!(results.get_obj::<Vec<usize>>(0).unwrap(), Some(&expected));
    Ok(())
}

pub fn eval_iterator_chain_collect(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        let iter_doubles = (0..10).map(|i| i*2);
        let iter_squares = (0..10).map(|j| j*j);
        let res_main = iter_doubles.chain(iter_squares).collect();
        pub fn main() { res_main }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;
    let vec = results
        .get_any(0)?
        .unwrap()
        .downcast_ref::<Vec<usize>>()
        .unwrap();

    let expected: Vec<usize> = {
        let iter_doubles = (0..10).map(|i| i * 2);
        let iter_squares = (0..10).map(|i| i * i);
        iter_doubles.chain(iter_squares).collect()
    };

    assert_eq!(vec, &expected);
    Ok(())
}

pub fn eval_iterator_map_collect_native_obj(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    #[derive(Debug, PartialEq, RustNativeObject)]
    struct MyObj(usize, usize);

    let make_obj = graph.native_function(|a: usize, b: usize| MyObj(a, b));
    graph.name(make_obj, "make_obj")?;

    graph.parse(stringify! {
        pub fn main() {
            (0..100)
                .map(|i:usize| make_obj(i, i*i))
                .collect()
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;

    let expected: Vec<_> = (0..100).map(|i| MyObj(i, i * i)).collect();

    assert_eq!(results.len(), 1);

    let actual = results.get_obj::<Vec<MyObj>>(0)?;
    assert_eq!(actual, Some(&expected));
    Ok(())
}

pub fn reduction_with_last_usage_of_var(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            let x = (0..10)
                .reduce(0, |a:usize, b:usize| a+1);
            (0..10)
                .map(|i:usize| {
                    let y = x+x;
                    let z = y+y;
                    i*z
                })
                .reduce(0, |a:usize, b:usize| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = (0..10)
        .map(|i| {
            let x = 5 + 5;
            let y = x + x;
            let z = y + y;
            i * z
        })
        .sum::<usize>();

    assert_eq!(result, expected);
    Ok(())
}

pub fn reduction_with_closure(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            let gen_closure = |x: usize| {
                |i:usize| {
                    let y = x+x;
                    let z = y+y;
                    i*z
                }
            };
            let x = (0..10)
                .reduce(0, |a:usize, b:usize| a+1);
            let closure = gen_closure(x);
            (0..10)
                .map(closure)
                .reduce(0, |a:usize, b:usize| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected = (0..10)
        .map(|i| {
            let x = 5 + 5;
            let y = x + x;
            let z = y + y;
            i * z
        })
        .sum::<usize>();

    assert_eq!(result, expected);
    Ok(())
}

// Currently, there is no way to mark that the `Vec<usize>` must be
// re-initialized for each iteration of the outer loop.  Because it
// does not depend on any function parameter, it is initialized as
// part of the global scope.

pub fn reduce_into_vec_of_vecs(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    #[derive(Debug, Clone, PartialEq, RustNativeObject)]
    struct RustObj(Vec<usize>);

    let new_obj =
        graph.native_function(|vec: &Vec<usize>| RustObj(vec.clone()));
    graph.name(new_obj, "new_obj")?;

    let new_vec_usize = graph.native_function(Vec::<usize>::new);
    graph.name(new_vec_usize, "new_vec_usize")?;

    let collect_into_vec_usize = graph
        .native_function(|vec: &mut Vec<usize>, item: usize| vec.push(item));
    graph.name(collect_into_vec_usize, "collect_into_vec_usize")?;

    let new_vec_obj = graph.native_function(Vec::<RustObj>::new);
    graph.name(new_vec_obj, "new_vec_obj")?;

    let collect_into_vec_obj =
        graph.native_function(|vec: &mut Vec<RustObj>, item: &RustObj| {
            vec.push(item.clone())
        });
    graph.name(collect_into_vec_obj, "collect_into_vec_obj")?;

    graph.parse(stringify! {
        pub fn main() {

            (0..3)
                .reduce(
                    new_vec_obj(),
                    |vec_obj, i: usize| {
                        let vec_usize = (0..i)
                            .reduce(
                                new_vec_usize(),
                                |vec_usize, j: usize| {
                                    collect_into_vec_usize(vec_usize, j)
                                }
                            );
                        let rust_obj = new_obj(vec_usize);
                        collect_into_vec_obj(vec_obj, rust_obj)
                    }
                )
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;

    let expected: Vec<RustObj> =
        (0..3).map(|i| RustObj((0..i).collect())).collect();

    assert_eq!(results.get_obj::<Vec<RustObj>>(0)?, Some(&expected));
    Ok(())
}

pub fn collect_into_vec_of_vecs(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    #[derive(RustNativeObject, Debug, Clone, PartialEq)]
    struct RustObj(Vec<usize>);

    let new_obj =
        graph.native_function(|vec: &Vec<usize>| RustObj(vec.clone()));
    graph.name(new_obj, "new_obj")?;

    let new_vec_usize = graph.native_function(Vec::<usize>::new);
    graph.name(new_vec_usize, "new_vec_usize")?;

    let collect_into_vec_usize = graph
        .native_function(|vec: &mut Vec<usize>, item: usize| vec.push(item));
    graph.name(collect_into_vec_usize, "collect_into_vec_usize")?;

    let new_vec_obj = graph.native_function(Vec::<RustObj>::new);
    graph.name(new_vec_obj, "new_vec_obj")?;

    let collect_into_vec_obj =
        graph.native_function(|vec: &mut Vec<RustObj>, item: &RustObj| {
            vec.push(item.clone())
        });
    graph.name(collect_into_vec_obj, "collect_into_vec_obj")?;

    graph.parse(stringify! {
        pub fn main() {
            (0..3)
                .map(|i| {
                    let vec_usize = (0..i).collect();
                    new_obj(vec_usize)
                })
                .collect()
        }
    })?;

    let vm = builder.build(&graph)?;
    let results = vm.local_eval().map_err(Into::into)?;

    let expected: Vec<RustObj> =
        (0..3).map(|i| RustObj((0..i).collect())).collect();

    assert_eq!(results.get_obj::<Vec<RustObj>>(0)?, Some(&expected));
    Ok(())
}

pub fn reduce_with_extent_none(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let func = graph.native_function(|| -> Option<usize> { None });
    graph.name(func, "func")?;

    graph.parse(stringify! {
        pub fn main() {
            let extent = func();
            (0..extent)
                .reduce(42, |a: usize, b:usize| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = 42;

    assert_eq!(result, expected);
    Ok(())
}

pub fn reduction_with_numeric_conditional_in_map(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let func = graph.native_function(|a: usize| -> Option<usize> {
        (a % 2 == 0).then_some(a)
    });
    graph.name(func, "func")?;

    graph.parse(stringify! {
        pub fn main() {
            (0..10)
                .map(|i| {
                    let j = i+1;
                    let cond = j*j > 10;
                    if cond {
                        j
                    } else {
                        42
                    }
                })
                .reduce(0, |a: usize, b:usize| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = (0..10)
        .map(|i| i + 1)
        .map(|i| if i * i > 10 { i } else { 42 })
        .sum();

    assert_eq!(result, expected);
    Ok(())
}

pub fn reduction_with_none_check_in_map(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let func = graph.native_function(|a: usize| -> Option<usize> {
        (a % 2 == 0).then_some(a)
    });
    graph.name(func, "func")?;

    graph.parse(stringify! {
        pub fn main() {
            (0..10)
                .map(|i| {
                    let b = func(i);
                    if b.is_some() {
                        b
                    } else {
                        42
                    }
                })
                .reduce(0, |a: usize, b:usize| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize =
        (0..10).map(|i| if i % 2 == 0 { i } else { 42 }).sum();

    assert_eq!(result, expected);
    Ok(())
}

pub fn boolean_and(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..10)
                .map(|i| {
                    if 3<i && i<7 {
                        10
                    } else {
                        1
                    }
                })
                .reduce(0, |a: usize, b:usize| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize =
        (0..10).map(|i| if 3 < i && i < 7 { 10 } else { 1 }).sum();

    assert_eq!(result, expected);
    Ok(())
}

pub fn boolean_or(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..10)
                .map(|i| {
                    if 3<i || i<7 {
                        10
                    } else {
                        1
                    }
                })
                .reduce(0, |a: usize, b:usize| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize =
        (0..10).map(|i| if 3 < i || i < 7 { 10 } else { 1 }).sum();

    assert_eq!(result, expected);
    Ok(())
}

pub fn boolean_not(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..10)
                .map(|i| {
                    if !(3<i) {
                        10
                    } else {
                        1
                    }
                })
                .reduce(0, |a: usize, b:usize| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = (0..10).map(|i| if 3 >= i { 10 } else { 1 }).sum();

    assert_eq!(result, expected);
    Ok(())
}

pub fn pass_string_object_to_native_function(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let format_int = graph.native_function(|value: usize| format!("{value}"));
    graph.name(format_int, "format_int")?;

    let parse_and_square = graph.native_function(|value: &String| {
        let as_int: usize = value.parse().unwrap();
        as_int * as_int
    });
    graph.name(parse_and_square, "parse_and_square")?;

    graph.parse(stringify! {
        pub fn main() {
            (0..10)
                .map(format_int)
                .map(parse_and_square)
                .reduce(0, |a: usize, b:usize| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;
    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = (0..10).map(|i| i * i).sum();

    assert_eq!(result, expected);
    Ok(())
}

pub fn pass_str_reference_to_native_function(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let format_int = graph.native_function(|value: usize| format!("{value}"));
    graph.name(format_int, "format_int")?;

    let parse_and_square = graph.native_function(|value: &str| {
        let as_int: usize = value.parse().unwrap();
        as_int * as_int
    });
    graph.name(parse_and_square, "parse_and_square")?;

    graph.parse(stringify! {
        pub fn main() {
            (0..10)
                .map(format_int)
                .map(parse_and_square)
                .reduce(0, |a: usize, b:usize| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;
    let expected: usize = (0..10).map(|i| i * i).sum();

    assert_eq!(result, expected);

    Ok(())
}

pub fn multiple_functions_in_one_vm(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main1() {
            100
        }

        pub fn main2() {
            200
        }
    })?;

    let vm = builder.build(&graph)?;
    let result1: usize = vm
        .get_function("main1")
        .map_err(Into::into)?
        .evaluate()
        .map_err(Into::into)?
        .try_into()?;
    let result2: usize = vm
        .get_function("main2")
        .map_err(Into::into)?
        .evaluate()
        .map_err(Into::into)?
        .try_into()?;

    assert_eq!(result1, 100);
    assert_eq!(result2, 200);

    Ok(())
}

pub fn other_functions_do_not_impact_performance(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let with_slow_function = {
        let mut graph = SymbolicGraph::new();

        graph.named_native_function("generate_num_iter", || 1000usize)?;

        graph.parse(stringify! {
            let res_fast = 100;
            let res_slow = (0..generate_num_iter())
                    .reduce(0, |a,b| a+b);

            pub fn fast() {
                res_fast
            }

            pub fn slow() {
                res_slow
            }
        })?;

        let vm = builder.build(&graph)?;
        let res = vm
            .get_function("fast")
            .map_err(Into::into)?
            .evaluate()
            .map_err(Into::into)?;
        res.stats().num_instructions_evaluated
    };

    let without_slow_function = {
        let mut graph = SymbolicGraph::new();

        graph.parse(stringify! {
            let res_fast = 100;

            pub fn fast() {
                res_fast
            }
        })?;

        let vm = builder.build(&graph)?;
        let res = vm
            .get_function("fast")
            .map_err(Into::into)?
            .evaluate()
            .map_err(Into::into)?;
        res.stats().num_instructions_evaluated
    };

    assert_eq!(with_slow_function, without_slow_function);

    Ok(())
}

pub fn use_same_reduction_function_in_multiple_locations(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        fn sum_to_n_squared(i: usize) {
            let j = i*i;
            let initial = 0;
            (0..j).reduce(initial, |a,b| {
                let reduced = a+b;
                reduced
            })
        }

        pub fn main() {
            let lhs = sum_to_n_squared(5);
            let rhs = sum_to_n_squared(10);
            let sum = lhs + rhs;
            sum
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = [5, 10].into_iter().flat_map(|i| 0..i * i).sum();

    assert_eq!(result, expected);

    Ok(())
}

pub fn reduction_with_enclosed_variable_from_inlined_function(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        fn sum_to_n_squared(i: usize) {
            (0..3).reduce(0, |a, b| a + i)
        }

        pub fn main() {
            let lhs = sum_to_n_squared(5);
            let rhs = sum_to_n_squared(10);
            let sum = lhs + rhs;
            sum
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = 3 * 5 + 3 * 10;

    assert_eq!(result, expected);

    Ok(())
}

pub fn reduction_with_identical_subexpr_in_condition_and_branch(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            (0..100)
                .reduce(0, |cumsum, n| {
                    let i = n / 10;
                    let j = n % 10;

                    if i+j < 15 {
                        let i = n / 10;
                        let j = n % 10;
                        cumsum + i*j
                    } else {
                        cumsum
                    }
                })
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = (0..100)
        .filter(|n| {
            let i = n / 10;
            let j = n % 10;
            i + j < 15
        })
        .map(|n| {
            let i = n / 10;
            let j = n % 10;
            i * j
        })
        .sum();

    assert_eq!(result, expected);

    Ok(())
}

pub fn use_global_var_from_multiple_public_functions(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.named_native_function("launder", |x: usize| x)?;

    graph.parse(stringify! {
        let upper_bound = launder(10);
        let limit = launder(50);
        let offset = launder(20);
        let iter = (0..upper_bound);

        pub fn main1() {
            iter
                .map(|i| i+offset)
                .reduce(0usize, |a,b| a+b)
        }

        pub fn main2() {
            iter
                .filter(|square| square < limit)
                .reduce(0usize, |a,b| a+b+offset)
        }
    })?;

    let vm = builder.build(&graph)?;

    let result1: usize = vm
        .get_function("main1")
        .map_err(Into::into)?
        .evaluate()
        .map_err(Into::into)?
        .try_into()?;
    let expected1: usize = (0..10).map(|i| i + 20).sum();
    assert_eq!(result1, expected1);

    let result2: usize = vm
        .get_function("main2")
        .map_err(Into::into)?
        .evaluate()
        .map_err(Into::into)?
        .try_into()?;
    let expected2: usize =
        (0..10).filter(|&i| i < 50).fold(0, |a, b| a + b + 20);
    assert_eq!(result2, expected2);

    Ok(())
}

pub fn conditional_with_unchanged_native_obj_in_else_branch(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    #[derive(RustNativeObject)]
    struct RustObj(usize);

    let mut graph = SymbolicGraph::new();

    graph.named_native_function("initialize", || RustObj(0usize))?;
    graph.named_native_function("incremented", |obj: &RustObj| {
        RustObj(obj.0 + 1)
    })?;

    graph.parse(stringify! {
        pub fn main() {
            (0..10)
                .reduce(initialize(), |value,i| {
                    let a = if i%2 == 0 {
                        incremented(value)
                    } else {
                        value
                    };
                    incremented(a)
                })
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm
        .local_eval()
        .map_err(Into::into)?
        .get_obj::<RustObj>(0)?
        .unwrap()
        .0;
    let expected = 15usize;
    assert_eq!(result, expected);

    Ok(())
}

pub fn lazy_static_evaluated_at_most_once(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let counter = Rc::new(RefCell::new(0usize));

    let func_counter = counter.clone();
    graph.named_native_function("func", move || {
        let mut counter_mut = func_counter.borrow_mut();
        *counter_mut += 1;
        *counter_mut
    })?;

    graph.parse(stringify! {
        pub fn main() {
            (0..10)
                .map(|i| lazy_static(|| func()))
                .reduce(0usize, |a,b| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = 10;
    assert_eq!(result, expected);

    assert_eq!(*counter.borrow(), 1usize);

    Ok(())
}

pub fn lazy_static_only_evaluated_when_used(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    let counter = Rc::new(RefCell::new(0usize));

    let func_counter = counter.clone();
    graph.named_native_function("func", move || {
        let mut counter_mut = func_counter.borrow_mut();
        *counter_mut += 1;
        *counter_mut
    })?;

    graph.parse(stringify! {
        pub fn main() {
            let num_iter = 10-10;
            (0..num_iter)
                .map(|i| lazy_static(|| func()))
                .reduce(0usize, |a,b| a+b)
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = 0;
    assert_eq!(result, expected);

    assert_eq!(*counter.borrow(), 0usize);

    Ok(())
}

pub fn prim_argument(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main(num: usize) {
            num + 10usize
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm
        .get_function("main")
        .map_err(Into::into)?
        .with_args([5usize])
        .map_err(Into::into)?
        .evaluate()
        .map_err(Into::into)?
        .try_into()?;

    let expected: usize = 15;
    assert_eq!(result, expected);

    Ok(())
}

pub fn native_argument(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    #[derive(RustNativeObject, PartialEq, Debug)]
    struct RustObj(usize, usize);

    graph.named_native_function("func", |obj: &RustObj| obj.0 + obj.1)?;

    graph.parse(stringify! {
        pub fn main(obj) {
            func(obj)
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm
        .get_function("main")
        .map_err(Into::into)?
        .with_args([RustObj(5, 10)])
        .map_err(Into::into)?
        .evaluate()
        .map_err(Into::into)?
        .try_into()?;

    let expected: usize = 15;
    assert_eq!(result, expected);

    Ok(())
}

pub fn bitwise_and(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            7 & 0xabcd1234
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = 7usize & 0xabcd1234usize;
    assert_eq!(result, expected);

    Ok(())
}

pub fn bitwise_or(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main() {
            7 | 0xabcd1230
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm.local_eval().map_err(Into::into)?.try_into()?;

    let expected: usize = 7usize | 0xabcd1230usize;
    assert_eq!(result, expected);

    Ok(())
}

pub fn conditional_using_bitwise_and(
    mut builder: impl Build<Error: Into<Error>>,
) -> Result<(), Error> {
    let mut graph = SymbolicGraph::new();

    graph.parse(stringify! {
        pub fn main(flags: u64) {
            if flags & 0x2u64 > 0u64 {
                100
            } else {
                200
            }
        }
    })?;

    let vm = builder.build(&graph)?;

    let result: usize = vm
        .get_function("main")
        .map_err(Into::into)?
        .with_args([0x143u64])
        .map_err(Into::into)?
        .evaluate()
        .map_err(Into::into)?
        .try_into()?;

    let expected: usize = 100;
    assert_eq!(result, expected);

    let result: usize = vm
        .get_function("main")
        .map_err(Into::into)?
        .with_args([0x141u64])
        .map_err(Into::into)?
        .evaluate()
        .map_err(Into::into)?
        .try_into()?;

    let expected: usize = 200;
    assert_eq!(result, expected);

    Ok(())
}
