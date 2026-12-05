use paste::paste;
use silex_environment::{
    CallbackState,
    CallbackType,
    EnvironmentError,
    FnInstance,
    FnParams,
    FnReturnType,
    ModuleMetadata,
    SysCallResult,
    VMContext,
};
use silex_types::{
    ClosureType,
    Heap,
    OwnedValue,
    Primitive,
    PrimitiveInteger,
    RuntimeValue,
    StackValue,
    Type,
    ValuePointer,
    U256,
};

use super::EnvironmentBuilder;
use crate::{environment::xstd::native, ConstFunctionError};

macro_rules! array_number_with_size {
    ($env: expr, $op: ident, $t: ident) => {
        paste! {
            fn [<with_size_ $op>](params: Vec<OwnedValue>) -> Result<OwnedValue, ConstFunctionError> {
                let count = params[0].as_u32()? as usize;
                let values = vec![OwnedValue::Primitive(Primitive::Integer(PrimitiveInteger::$t(Default::default()))); count];
                Ok(OwnedValue::Object(values))
            }

            // Registering the generated function in the environment
            $env.register_const_function_with_comment(
                // Function name as a string
                "with_size",
                Type::Array(Box::new(Type::$t)),
                vec![("size", Type::U32)],
                // The function ptr
                [<with_size_ $op>],
                concat!("Creates an array of ", stringify!($t), " zero values with the requested size at compile time.")
            );
        }
    };
}

pub fn register<M>(env: &mut EnvironmentBuilder<M>) {
    env.register_native_function_with_comment("len", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![], native(len), 2, Some(Type::U32), "Returns the number of elements in the array.");
    env.register_native_function_with_comment("push", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![("element", Type::T(Some(0)))], native(push), 4, None, "Appends an element to the end of the array.");
    env.register_native_function_with_comment("remove", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![("index", Type::U32)], native(remove), 10, Some(Type::T(Some(0))), "Removes and returns the element at the index, shifting later elements left.");
    env.register_native_function_with_comment("swap_remove", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![("index", Type::U32)], native(swap_remove), 16, Some(Type::T(Some(0))), "Removes and returns the element at the index by swapping in the last element.");
    env.register_native_function_with_comment("insert", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![("index", Type::U32), ("element", Type::T(Some(0)))], native(insert), 10, None, "Inserts an element at the index, shifting later elements right.");
    env.register_native_function_with_comment("index_of", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![("element", Type::T(Some(0)))], native(index_of), 10, Some(Type::Optional(Box::new(Type::U32))), "Returns the first index of the element, or null when absent.");

    env.register_native_function_with_comment("pop", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![], native(pop), 2, Some(Type::Optional(Box::new(Type::T(Some(0))))), "Removes and returns the last element, or null when empty.");
    env.register_native_function_with_comment("slice", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![("range", Type::Range(Box::new(Type::U32)))], native(slice), 10, Some(Type::Array(Box::new(Type::T(Some(0))))), "Returns a shallow slice of the array for the range.");
    env.register_native_function_with_comment("contains", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![("element", Type::T(Some(0)))], native(contains), 20, Some(Type::Bool), "Returns true when the array contains the element.");
    env.register_native_function_with_comment("get", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![("index", Type::U32)], native(get), 2, Some(Type::Optional(Box::new(Type::T(Some(0))))), "Returns the element at the index, or null if out of bounds.");
    env.register_native_function_with_comment("first", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![], native(first), 2, Some(Type::Optional(Box::new(Type::T(Some(0))))), "Returns the first element, or null when empty.");
    env.register_native_function_with_comment("last", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![], native(last), 2, Some(Type::Optional(Box::new(Type::T(Some(0))))), "Returns the last element, or null when empty.");

    env.register_native_function_with_comment("extend", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![("other", Type::Array(Box::new(Type::T(Some(0)))))], native(extend), 10, None, "Appends all elements from another array.");
    env.register_native_function_with_comment("concat", Some(Type::Array(Box::new(Type::Array(Box::new(Type::T(Some(0))))))), vec![], native(concat), 10, Some(Type::Array(Box::new(Type::T(Some(0))))), "Flattens one level of nested arrays into a single array.");
    env.register_native_function_with_comment("split_off", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![("index", Type::U32)], native(split_off), 10, Some(Type::Array(Box::new(Type::T(Some(0))))), "Splits the array at the index, keeping the first part and returning the second.");
    env.register_native_function_with_comment("truncate", Some(Type::Array(Box::new(Type::T(Some(0))))), vec![("size", Type::U32)], native(truncate), 10, None, "Shortens the array to the requested size.");

    // Transform a Type::Array(U8) into bytes easily
    env.register_native_function_with_comment("to_bytes", Some(Type::Array(Box::new(Type::U8))), vec![], native(to_bytes), 2, Some(Type::Bytes), "Converts an array of u8 values into bytes.");

    // OwnedValue function
    env.register_const_function_with_comment("with", Type::Array(Box::new(Type::T(Some(0)))), vec![("size", Type::U32), ("default", Type::T(Some(0)))], const_with, "Creates an array filled with the default value at compile time.");

    // Sort function
    // Only works with primitive types that implement Ord
    env.register_native_function_with_comment(
        "sort",
        Some(Type::Array(Box::new(Type::T(Some(0))))),
        vec![("ascending", Type::Bool)],
        native(sort),
        40,
        None,
        "Sorts the array in ascending or descending order.",
    );

    env.register_native_function_with_comment(
        "reverse",
        Some(Type::Array(Box::new(Type::T(Some(0))))),
        vec![],
        native(reverse),
        20,
        None,
        "Reverses the array in place.",
    );

    env.register_native_function_with_comment(
        "map",
        Some(Type::Array(Box::new(Type::T(Some(0))))),
        vec![
            ("mapper", Type::Closure(ClosureType::new(
                vec![Type::T(Some(0))],
                Some(Type::Any)
            )))
        ],
        native(map),
        20,
        Some(Type::Array(Box::new(Type::Any))),
        "Calls the mapper for each element and returns the mapped values. The array is unavailable while mapping.",
    );

    // O(n) to build key cache + sort by key implementation
    // Keys may be integers or bytes.
    env.register_native_function_with_comment(
        "sort_by_key",
        Some(Type::Array(Box::new(Type::T(Some(0))))),
        vec![
            ("key_fn", Type::Closure(ClosureType::new(
                vec![Type::T(Some(0))],
                Some(Type::Any)
            ))),
            ("ascending", Type::Bool),
        ],
        native(sort_by_key),
        60,
        None,
        "Sorts the array by keys returned from the key function. The array is unavailable while keys are computed.",
    );

    array_number_with_size!(env, u8, U8);
    array_number_with_size!(env, u16, U16);
    array_number_with_size!(env, u32, U32);
    array_number_with_size!(env, u64, U64);
    array_number_with_size!(env, u128, U128);
    array_number_with_size!(env, u256, U256);
}

// native functions
fn len<'metadata, M>(zelf: FnInstance, _: FnParams, _: &ModuleMetadata<'metadata, M>, _context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let len = zelf?.as_vec(heap)?.len();
    Ok(SysCallResult::Return(Primitive::Integer(PrimitiveInteger::U32(len as u32)).into()))
}

fn push<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, _context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let zelf = zelf?;
    if zelf.as_vec(heap)?.len() >= u32::MAX as usize {
        return Err(EnvironmentError::OutOfMemory)
    }
    let param = parameters.remove(0);
    let value = param.into_owned(heap)?;
    let id = heap.insert(value);
    zelf.as_mut_vec(heap)?.push(id);
    Ok(SysCallResult::None)
}

fn remove<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let index = parameters.remove(0).into_owned(heap)?.as_u32()? as usize;
    let zelf = zelf?;
    let len = zelf.as_vec(heap)?.len();
    if index >= len {
        return Err(EnvironmentError::OutOfBounds(index, len))
    }
    let shift_len = len - index;
    context.increase_gas_usage((shift_len as u64) * 5)?;
    Ok(SysCallResult::Return(zelf.as_mut_vec(heap)?.remove(index).into()))
}

fn swap_remove<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let index = parameters.remove(0).into_owned(heap)?.as_u32()? as usize;
    let zelf = zelf?;
    let array = zelf.as_vec(heap)?;
    if index >= array.len() {
        return Err(EnvironmentError::OutOfBounds(index, array.len()))
    }
    // Preserve the legacy size-based charge; removal itself moves a handle.
    let memory = array[index].as_ref(heap).calculate_memory_usage(heap, context.memory_left())?;
    context.increase_gas_usage(memory as u64)?;
    Ok(SysCallResult::Return(zelf.as_mut_vec(heap)?.swap_remove(index).into()))
}

fn insert<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let index = parameters.remove(0).into_owned(heap)?.as_u32()? as usize;
    let param = parameters.remove(0);
    let value = param.into_owned(heap)?;
    let zelf = zelf?;
    let len = zelf.as_vec(heap)?.len();
    if index >= len {
        return Err(EnvironmentError::OutOfBounds(index, len))
    }
    if len >= u32::MAX as usize || len + 1 > u32::MAX as usize {
        return Err(EnvironmentError::OutOfMemory)
    }
    let shift_len = len - index;
    context.increase_gas_usage((shift_len as u64) * 5)?;
    let id = heap.insert(value);
    zelf.as_mut_vec(heap)?.insert(index, id);
    Ok(SysCallResult::None)
}

fn index_of<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let value = &parameters[0];
    let handle = value.as_ref(heap);
    let zelf = zelf?;
    let vec = zelf.as_vec(heap)?;

    // we need to go through all elements in the slice, thus we increase the gas usage
    context.increase_gas_usage((vec.len() as u64) * 5)?;

    for (i, v) in vec.iter().enumerate() {
        if v.as_ref(heap).equals(handle, heap, context)? {
            return Ok(SysCallResult::Return(Primitive::Integer(PrimitiveInteger::U32(i as u32)).into()))
        }
    }

    Ok(Primitive::Null.into())
}

fn pop<'metadata, M>(zelf: FnInstance, _: FnParams, _: &ModuleMetadata<'metadata, M>, _context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let zelf = zelf?;
    let array = zelf.as_mut(heap).as_mut_vec()?;
    if let Some(value) = array.pop() {
        Ok(SysCallResult::Return(value.into()))
    } else {
        Ok(SysCallResult::Return(Primitive::Null.into()))
    }
}

fn slice<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let param = &parameters[0];
    let range = param.as_ref(heap).as_range()?;
    let start = Primitive::Integer(range.start()).as_u32()?;
    let end = Primitive::Integer(range.end()).as_u32()?;
    let zelf = zelf?;
    let array = zelf.as_vec(heap)?;
    let len = array.len() as u32;
    if start >= len || end >= len || start >= end {
        return Err(EnvironmentError::InvalidRange(start, end))
    }
    context.increase_gas_usage((array.len() as u64) * 5)?;
    let slice = array[start as usize..end as usize].to_vec();
    Ok(SysCallResult::Return(RuntimeValue::Object(slice).into()))
}

fn contains<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let value = &parameters[0];
    let handle = value.as_ref(heap);
    let zelf = zelf?;
    let vec = zelf.as_vec(heap)?;

    // we need to go through all elements in the slice, thus we increase the gas usage
    context.increase_gas_usage((vec.len() as u64) * 5)?;

    for value in vec {
        if value.as_ref(heap).equals(handle, heap, context)? {
            return Ok(SysCallResult::Return(Primitive::Boolean(true).into()));
        }
    }
    Ok(SysCallResult::Return(Primitive::Boolean(false).into()))
}

fn get<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, _context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let index = parameters.remove(0).into_owned(heap)?.as_u32()? as usize;
    let zelf = zelf?;
    let vec = zelf.as_vec(heap)?;
    if let Some(value) = vec.get(index) {
        Ok(SysCallResult::Return(value.clone_value(heap).into()))
    } else {
        Ok(SysCallResult::Return(Primitive::Null.into()))
    }
}

fn first<'metadata, M>(zelf: FnInstance, _: FnParams, _: &ModuleMetadata<'metadata, M>, _context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let zelf = zelf?;
    let vec = zelf.as_vec(heap)?;
    if let Some(value) = vec.first() {
        Ok(SysCallResult::Return(value.clone_value(heap).into()))
    } else {
        Ok(SysCallResult::Return(Primitive::Null.into()))
    }
}

fn last<'metadata, M>(zelf: FnInstance, _: FnParams, _: &ModuleMetadata<'metadata, M>, _context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let zelf = zelf?;
    let vec = zelf.as_vec(heap)?;
    if let Some(value) = vec.last() {
        Ok(SysCallResult::Return(value.clone_value(heap).into()))
    } else {
        Ok(SysCallResult::Return(Primitive::Null.into()))
    }
}

fn extend<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let other = parameters.remove(0).into_owned(heap)?.to_vec()?;
    context.increase_gas_usage(other.len() as _)?;
    let zelf = zelf?;
    let array = zelf.as_mut_vec(heap)?;
    if other.len() as u64 + array.len() as u64 > u32::MAX as u64 {
        return Err(EnvironmentError::OutOfMemory)
    }
    array.extend(other);
    Ok(SysCallResult::None)
}

fn concat<'metadata, M>(zelf: FnInstance, _: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let zelf = zelf?;
    let vec = zelf.as_vec(heap)?;
    context.increase_gas_usage(vec.len() as u64)?;

    let mut result = Vec::new();
    for el in vec.iter() {
        let v = el.as_ref(heap).as_vec()?;

        context.increase_gas_usage(v.len() as u64)?;
        // Check len is <= u32::MAX
        if result.len() as u64 + v.len() as u64 > u32::MAX as u64 {
            return Err(EnvironmentError::OutOfMemory)
        }

        result.extend(v.iter().cloned());
    }

    Ok(SysCallResult::Return(RuntimeValue::Object(result).into()))
}

fn const_with(mut params: Vec<OwnedValue>) -> Result<OwnedValue, ConstFunctionError> {
    let default = params.remove(1);
    let count = params[0].as_u32()? as usize;
    let values = vec![default; count];
    Ok(OwnedValue::Object(values))
}

fn to_bytes<'metadata, M>(zelf: FnInstance, _: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let zelf = zelf?;
    let values = zelf.as_vec(heap)?;
    let len = values.len();

    context.increase_gas_usage(len as _)?;

    let bytes = values.iter()
        .map(|v| v.as_ref(heap).as_u8())
        .collect::<Result<Vec<_>, _>>()?;

    Ok(SysCallResult::Return(RuntimeValue::Bytes(bytes).into()))
}

fn split_off<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let index = parameters.remove(0).into_owned(heap)?.as_u32()? as usize;
    let zelf = zelf?;
    let len = zelf.as_vec(heap)?.len();
    if index > len {
        return Err(EnvironmentError::OutOfBounds(index, len))
    }
    context.increase_gas_usage((len - index) as u64)?;
    let second = zelf.as_mut_vec(heap)?.split_off(index);
    Ok(SysCallResult::Return(RuntimeValue::Object(second).into()))
}

fn truncate<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let size = parameters.remove(0).into_owned(heap)?.as_u32()? as usize;
    let zelf = zelf?;
    let len = zelf.as_vec(heap)?.len();
    if size > len {
        return Err(EnvironmentError::OutOfBounds(size, len))
    }
    context.increase_gas_usage((len - size) as u64)?;
    zelf.as_mut_vec(heap)?.truncate(size);
    Ok(SysCallResult::None)
}

fn sort<'metadata, M>(zelf: FnInstance, params: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let zelf = zelf?;
    let ascending = params[0].as_bool(heap)?;
    heap.with_value(zelf, |value, heap| {
        let array = value.as_mut_vec()?;
        if array.is_empty() {
            return Ok(SysCallResult::None);
        }

        let mut memory = check_sort_budget(array.len(), context)?;
        let result = (|| {
            let mut keys = Vec::with_capacity(array.len());
            for id in array.iter() {
                keys.push(OrdKey::from_value(id.clone().into(), heap, context, &mut memory)?);
            }
            let order = sort_order(&keys, ascending, context)?;
            reorder(array, order.into_iter());
            Ok(SysCallResult::None)
        })();
        context.decrease_memory_usage(memory);
        result
    })
}

fn check_sort_budget(len: usize, context: &mut VMContext) -> Result<usize, EnvironmentError> {
    let count = len as u64;
    let gas = count.checked_mul(u64::from(count.ilog2()) + 5)
        .ok_or(EnvironmentError::GasOverflow)?;
    context.increase_gas_usage(gas)?;

    // Fixed accounting for a key, two merge buffers, and the final permutation.
    let bytes = len.checked_mul(64 + 3 * 8).ok_or(EnvironmentError::OutOfMemory)?;
    context.increase_memory_usage(bytes)?;
    Ok(bytes)
}

fn sort_order(keys: &[OrdKey], ascending: bool, context: &mut VMContext) -> Result<Vec<usize>, EnvironmentError> {
    let len = keys.len();
    let passes = usize::BITS - len.saturating_sub(1).leading_zeros();
    let longest = keys.iter().map(OrdKey::byte_len).max().unwrap_or(0);
    // Each merge pass compares at most len pairs. A comparison can read at most
    // the longest key's byte length.
    let gas = (longest.div_ceil(8) as u64)
        .checked_mul(len as u64)
        .and_then(|gas| gas.checked_mul(u64::from(passes)))
        .ok_or(EnvironmentError::GasOverflow)?;
    context.increase_gas_usage(gas)?;

    let mut order: Vec<_> = (0..len).collect();
    let mut scratch = vec![0; len];
    let mut width = 1;
    while width < len {
        let chunk = width.saturating_mul(2);
        for (source, target) in order.chunks(chunk).zip(scratch.chunks_mut(chunk)) {
            let (left, right) = source.split_at(width.min(source.len()));
            let (mut l, mut r) = (0, 0);
            for slot in target {
                if r == right.len() || (l < left.len() && {
                    let ordering = keys[left[l]].cmp(&keys[right[r]]);
                    if ascending { !ordering.is_gt() } else { !ordering.is_lt() }
                }) {
                    *slot = left[l];
                    l += 1;
                } else {
                    *slot = right[r];
                    r += 1;
                }
            }
        }
        std::mem::swap(&mut order, &mut scratch);
        width = chunk;
    }
    Ok(order)
}

// The sorted order maps each target index to its original source index.
// Invert it so swaps can move each element to its target without cloning it.
fn reorder<T>(values: &mut [T], order: impl Iterator<Item = usize>) {
    let mut positions = vec![0; values.len()];
    for (target, source) in order.enumerate() {
        positions[source] = target;
    }
    for source in 0..values.len() {
        while positions[source] != source {
            let target = positions[source];
            values.swap(source, target);
            positions.swap(source, target);
        }
    }
}

fn reverse<'metadata, M>(zelf: FnInstance, _: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let zelf = zelf?;
    let len = zelf.as_vec(heap)?.len();
    context.increase_gas_usage((len / 2) as u64)?;
    zelf.as_mut_vec(heap)?.reverse();
    Ok(SysCallResult::None)
}

pub struct MapState {
    closure_ptr: StackValue,
    receiver: StackValue,
    array: RuntimeValue,
    mapped: Vec<ValuePointer>,
    memory: usize,
}

fn map<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let key_fn = parameters.remove(0);
    let zelf = zelf?;

    let vec = zelf.as_vec(heap)?;
    let Some(first) = vec.first().cloned() else {
        return Ok(SysCallResult::Return(zelf.take()))
    };
    let len = vec.len();
    let gas = (len as u64).checked_mul(10).ok_or(EnvironmentError::GasOverflow)?;
    context.increase_gas_usage(gas)?;
    // Account for the result array, its handles, and one heap slot per item.
    let memory = len.checked_mul(8 + 64).and_then(|bytes| bytes.checked_add(32))
        .ok_or(EnvironmentError::OutOfMemory)?;
    context.increase_memory_usage(memory)?;

    fn map_callback<'params, 'ty, 'r, M>(
        state: CallbackState,
        params: FnParams<'params>,
        heap: &mut Heap,
        context: &mut VMContext<'ty, 'r>,
    ) -> Result<SysCallResult<M>, EnvironmentError> {
        let mut state = state
            .downcast::<MapState>()
            .map_err(|_| EnvironmentError::InvalidCallbackState)?;

        let next = (|| {
            if !matches!(state.receiver.as_ref(heap), RuntimeValue::Primitive(Primitive::Null)) {
                return Err(EnvironmentError::Static("array replaced during map"));
            }

            let result = params
                .first_mut()
                .map(StackValue::take)
                .ok_or(EnvironmentError::InvalidCallbackParameters)?;
            let value = result.as_ref(heap);
            let bytes = value.calculate_memory_usage(heap, context.memory_left())?;
            context.increase_memory_usage(bytes)?;
            state.memory += bytes;
            match value {
                RuntimeValue::Primitive(primitive) if !primitive.is_string() => {}
                _ => context.charge_bytes(bytes)?,
            }

            let value = result.into_owned(heap)?;
            state.mapped.push(heap.insert(value));
            Ok(state.array.as_vec()?.get(state.mapped.len()).cloned())
        })();

        match next {
            Ok(Some(next)) => Ok(SysCallResult::ExecuteAndCallback {
                ptr: state.closure_ptr.clone(),
                params: vec![next.into()],
                state,
                callback_params_len: 1,
                callback: CallbackType::Sync(map_callback),
            }),
            done => {
                std::mem::swap(state.receiver.as_mut(heap), &mut state.array);
                context.decrease_memory_usage(state.memory);
                done?;
                Ok(SysCallResult::Return(RuntimeValue::Object(state.mapped).into()))
            }
        }
    }

    let mut array = RuntimeValue::default();
    std::mem::swap(zelf.as_mut(heap), &mut array);
    Ok(SysCallResult::ExecuteAndCallback {
        ptr: key_fn.clone(),
        params: vec![first.into()],
        state: Box::new(MapState {
            closure_ptr: key_fn,
            receiver: zelf.take(),
            array,
            mapped: Vec::with_capacity(len),
            memory,
        }),
        callback_params_len: 1,
        callback: CallbackType::Sync(map_callback),
    })
}

struct SortByKeyState {
    closure_ptr: StackValue,
    receiver: StackValue,
    array: RuntimeValue,
    cache: Vec<OrdKey>,
    memory: usize,
    ascending: bool,
}

#[derive(Debug, PartialEq, Eq, PartialOrd, Ord)]
enum OrdKey {
    U8(u8),
    U16(u16),
    U32(u32),
    U64(u64),
    U128(u128),
    U256(U256),
    Bytes(Vec<u8>),
}

impl OrdKey {
    #[inline]
    const fn kind(&self) -> OrdKeyKind {
        match self {
            OrdKey::U8(_) => OrdKeyKind::U8,
            OrdKey::U16(_) => OrdKeyKind::U16,
            OrdKey::U32(_) => OrdKeyKind::U32,
            OrdKey::U64(_) => OrdKeyKind::U64,
            OrdKey::U128(_) => OrdKeyKind::U128,
            OrdKey::U256(_) => OrdKeyKind::U256,
            OrdKey::Bytes(_) => OrdKeyKind::Bytes,
        }
    }

    fn byte_len(&self) -> usize {
        match self {
            Self::Bytes(bytes) => bytes.len(),
            _ => 0,
        }
    }

    fn from_value(
        value: StackValue, heap: &mut Heap, context: &mut VMContext, memory: &mut usize,
    ) -> Result<Self, EnvironmentError> {
        match value.as_ref(heap) {
            RuntimeValue::Primitive(Primitive::Integer(PrimitiveInteger::U8(v))) => Ok(Self::U8(*v)),
            RuntimeValue::Primitive(Primitive::Integer(PrimitiveInteger::U16(v))) => Ok(Self::U16(*v)),
            RuntimeValue::Primitive(Primitive::Integer(PrimitiveInteger::U32(v))) => Ok(Self::U32(*v)),
            RuntimeValue::Primitive(Primitive::Integer(PrimitiveInteger::U64(v))) => Ok(Self::U64(*v)),
            RuntimeValue::Primitive(Primitive::Integer(PrimitiveInteger::U128(v))) => Ok(Self::U128(*v)),
            RuntimeValue::Primitive(Primitive::Integer(PrimitiveInteger::U256(v))) => Ok(Self::U256(*v)),
            RuntimeValue::Bytes(bytes) => {
                context.increase_memory_usage(bytes.len())?;
                *memory += bytes.len();
                context.charge_bytes(bytes.len())?;
                let RuntimeValue::Bytes(bytes) = value.into_value(heap) else {
                    unreachable!("validated byte sort key");
                };
                Ok(Self::Bytes(bytes))
            }
            _ => Err(EnvironmentError::Static("only supports primitive types that implement Ord")),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum OrdKeyKind {
    U8,
    U16,
    U32,
    U64,
    U128,
    U256,
    Bytes,
}

fn sort_by_key<'metadata, M>(zelf: FnInstance, parameters: FnParams, _: &ModuleMetadata<'metadata, M>, context: &mut VMContext, heap: &mut Heap) -> FnReturnType<M> {
    let ascending = parameters.remove(1).into_owned(heap)?.as_bool()?;
    let key_fn = parameters.remove(0);
    let zelf = zelf?;

    // First we need to prepare a state with all the mapped keys
    let vec = zelf.as_vec(heap)?;

    let Some(first) = vec.first().cloned() else {
        return Ok(SysCallResult::None)
    };

    let len = vec.len();
    let memory = check_sort_budget(len, context)?;

    fn sort_by_key_callback<'params, 'ty, 'r, M>(
        state: CallbackState,
        params: FnParams<'params>,
        heap: &mut Heap,
        context: &mut VMContext<'ty, 'r>,
    ) -> Result<SysCallResult<M>, EnvironmentError> {
        let mut state = state
            .downcast::<SortByKeyState>()
            .map_err(|_| EnvironmentError::InvalidCallbackState)?;

        let next = (|| {
            if !matches!(state.receiver.as_ref(heap), RuntimeValue::Primitive(Primitive::Null)) {
                return Err(EnvironmentError::Static("array replaced during sort_by_key"));
            }
            let key = params
                .first_mut()
                .map(StackValue::take)
                .ok_or(EnvironmentError::InvalidCallbackParameters)?;
            let key = OrdKey::from_value(key, heap, context, &mut state.memory)?;
            if state.cache.first().is_some_and(|first| first.kind() != key.kind()) {
                return Err(EnvironmentError::Static("sort_by_key require that all keys must be of the same type"));
            }
            state.cache.push(key);

            let array = state.array.as_mut_vec()?;
            if let Some(next) = array.get(state.cache.len()).cloned() {
                return Ok(Some(next));
            }

            let order = sort_order(&state.cache, state.ascending, context)?;
            reorder(array, order.into_iter());
            Ok(None)
        })();

        match next {
            Ok(Some(next)) => Ok(SysCallResult::ExecuteAndCallback {
                ptr: state.closure_ptr.clone(),
                params: vec![next.into()],
                state,
                callback_params_len: 1,
                callback: CallbackType::Sync(sort_by_key_callback),
            }),
            done => {
                std::mem::swap(state.receiver.as_mut(heap), &mut state.array);
                context.decrease_memory_usage(state.memory);
                done?;
                Ok(SysCallResult::None)
            }
        }
    }

    let mut array = RuntimeValue::default();
    std::mem::swap(zelf.as_mut(heap), &mut array);
    Ok(SysCallResult::ExecuteAndCallback {
        ptr: key_fn.clone(),
        params: vec![first.into()],
        state: Box::new(SortByKeyState {
            closure_ptr: key_fn,
            receiver: zelf.take(),
            array,
            cache: Vec::with_capacity(len),
            memory,
            ascending,
        }),
        callback_params_len: 1,
        callback: CallbackType::Sync(sort_by_key_callback),
    })
}

#[cfg(test)]
mod tests {
    #[test]
    fn nested_array_callbacks_share_the_same_memory_limit() {
        use super::*;

        fn resume(result: SysCallResult<()>, heap: &mut Heap, context: &mut VMContext) -> FnReturnType<()> {
            let SysCallResult::ExecuteAndCallback { state, callback: CallbackType::Sync(callback), .. } = result else {
                panic!("expected an array callback");
            };
            let mut params = vec![RuntimeValue::Bytes(vec![0; 72]).into()];
            callback(state, &mut params, heap, context)
        }

        let module = silex_bytecode::Module::new();
        let environment = EnvironmentBuilder::<()>::default().build();
        let metadata = ModuleMetadata {
            module: (&module).into(),
            environment: (&environment).into(),
            metadata: (&()).into(),
        };
        for sorting in [false, true] {
            let mut heap = unsafe { Heap::new() };
            let mut context = VMContext::with_gas_limit(1_000);
            context.set_memory_price_per_byte(0);
            context.increase_memory_usage(context.memory_left() - 480).unwrap();
            let start = |heap: &mut Heap, context: &mut VMContext| {
                let items = [1u64, 2].map(|value| heap.insert(PrimitiveInteger::U64(value).into()));
                let mut receiver = StackValue::from(heap.insert(RuntimeValue::Object(items.into())));
                let mut params = vec![Primitive::Null.into()];
                if sorting {
                    params.push(Primitive::Boolean(true).into());
                    sort_by_key(Ok(&mut receiver), &mut params, &metadata, context, heap).unwrap()
                } else {
                    map(Ok(&mut receiver), &mut params, &metadata, context, heap).unwrap()
                }
            };

            let outer = start(&mut heap, &mut context);
            let outer = resume(outer, &mut heap, &mut context).unwrap();
            let outer_bytes = if sorting { 248 } else { 280 };
            assert_eq!(context.memory_left(), 480 - outer_bytes);
            let inner = start(&mut heap, &mut context);
            assert!(resume(inner, &mut heap, &mut context).is_err());
            assert_eq!(context.memory_left(), 480 - outer_bytes);
            assert!(context.get_gas_left() > 900);
            resume(outer, &mut heap, &mut context).unwrap();
            assert_eq!(context.memory_left(), 480);
        }
    }

    #[test]
    fn array_map_checks_memory_held_by_previous_results() {
        use super::*;
        use silex_types::ValueError;

        let mut heap = unsafe { Heap::new() };
        let items = [1u64, 2].map(|value| heap.insert(PrimitiveInteger::U64(value).into()));
        let array = heap.insert(RuntimeValue::Object(items.into()));
        let mut receiver = array.clone().into();
        let mut params = vec![Primitive::Null.into()];
        let mut context = VMContext::default();
        context.set_memory_price_per_byte(0);
        // The fixed 176-byte output buffer and one 40-byte result fit. Two do not.
        context.increase_memory_usage(context.memory_left() - 255).unwrap();
        let module = silex_bytecode::Module::new();
        let environment = EnvironmentBuilder::<()>::default().build();
        let metadata = ModuleMetadata {
            module: (&module).into(),
            environment: (&environment).into(),
            metadata: (&()).into(),
        };
        let result = map(Ok(&mut receiver), &mut params, &metadata, &mut context, &mut heap).unwrap();
        let resume = |result, heap: &mut Heap, context: &mut VMContext| {
            let SysCallResult::ExecuteAndCallback { state, callback: CallbackType::Sync(callback), .. } = result else {
                panic!("expected a map callback");
            };
            let mut params = vec![RuntimeValue::Bytes(vec![0; 8]).into()];
            callback(state, &mut params, heap, context)
        };

        let result = resume(result, &mut heap, &mut context).unwrap();
        assert_eq!(context.memory_left(), 39);
        assert!(matches!(array.as_ref(&heap), RuntimeValue::Primitive(Primitive::Null)));
        assert!(matches!(
            resume(result, &mut heap, &mut context),
            Err(EnvironmentError::ValueError(ValueError::MaxMemoryReached(40, 39)))
        ));
        assert_eq!(context.memory_left(), 255);
        let items = array.as_ref(&heap).as_vec().unwrap();
        assert_eq!(items.len(), 2);
        assert_eq!(items[0].as_ref(&heap).as_u64().unwrap(), 1);
        assert_eq!(items[1].as_ref(&heap).as_u64().unwrap(), 2);
    }

    #[test]
    fn byte_sort_prepays_for_the_longest_key_on_each_merge_pass() {
        use super::{sort_order, EnvironmentError, OrdKey, VMContext};

        let keys = [OrdKey::Bytes(vec![2; 17]), OrdKey::Bytes(vec![1]), OrdKey::Bytes(vec![2; 17])];
        let mut context = VMContext::with_gas_limit(17);
        assert!(matches!(
            sort_order(&keys, true, &mut context),
            Err(EnvironmentError::NotEnoughGas { limit: 17, actual: 18 })
        ));
        let mut context = VMContext::with_gas_limit(18);
        assert_eq!(sort_order(&keys, true, &mut context).unwrap(), [1, 0, 2]);
        context.reset_usage();
        assert_eq!(sort_order(&keys, false, &mut context).unwrap(), [0, 2, 1]);
    }

    #[test]
    fn byte_keys_check_cumulative_cache_memory_before_copying() {
        use super::{EnvironmentError, Heap, OrdKey, RuntimeValue, VMContext};

        let mut heap = unsafe { Heap::new() };
        let key = heap.insert(RuntimeValue::Bytes(vec![0; 16]));
        let mut context = VMContext::default();
        context.set_memory_price_per_byte(0);
        context.increase_memory_usage(context.memory_left() - 31).unwrap();
        context.increase_memory_usage(16).unwrap();
        let mut memory = 16;
        assert!(matches!(
            OrdKey::from_value(key.clone().into(), &mut heap, &mut context, &mut memory),
            Err(EnvironmentError::OutOfMemory)
        ));
        assert_eq!(memory, 16);
        assert_eq!(context.memory_left(), 15);
        assert_eq!(context.current_gas_usage(), 0);

        let mut context = VMContext::with_gas_limit(15);
        let mut memory = 0;
        assert!(matches!(
            OrdKey::from_value(key.into(), &mut heap, &mut context, &mut memory),
            Err(EnvironmentError::NotEnoughGas { limit: 15, actual: 16 })
        ));
        assert_eq!(memory, 0);
    }

    #[test]
    fn test_ord_key_ordering() {
        use super::OrdKey;

        let key1 = OrdKey::U32(10);
        let key2 = OrdKey::U32(20);
        let key3 = OrdKey::U64(10);

        assert!(key1 < key2);
        assert!(key2 > key1);
        assert!(key1 != key3);

        let key4 = OrdKey::Bytes(vec![1, 2, 3]);
        let key5 = OrdKey::Bytes(vec![1, 2, 4]);
        assert!(key4 < key5);
    }

    #[test]
    fn reordering_moves_values_through_permutation_cycles() {
        use super::reorder;

        struct Item(usize);
        for order in [
            vec![],
            vec![0],
            vec![0, 1, 2, 3],
            vec![3, 2, 1, 0],
            vec![2, 0, 3, 1],
            vec![1, 2, 0, 4, 3],
        ] {
            let mut values: Vec<_> = (0..order.len()).map(Item).collect();
            reorder(&mut values, order.iter().copied());
            let actual: Vec<_> = values.iter().map(|item| item.0).collect();
            assert_eq!(actual, order);
        }
    }
}
