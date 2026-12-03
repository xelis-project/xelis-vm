use crate::{Heap, HeapError, OpaqueChild, OwnedValue, RuntimeValue, ValueError};

pub(super) fn calculate_depth(
    root: OpaqueChild<'_>,
    heap: Option<&Heap>,
    max_depth: usize,
) -> Result<usize, ValueError> {
    let mut work = vec![(root, 0usize)];
    let mut deepest = 0;

    while let Some((child, depth)) = work.pop() {
        if depth > max_depth {
            return Err(ValueError::MaxDepthReached);
        }
        deepest = deepest.max(depth);

        let child = match child {
            OpaqueChild::Pointer(id) => {
                let heap = heap.ok_or(HeapError::NonPortableValue)?;
                OpaqueChild::Value(id.as_ref(heap))
            }
            child => child,
        };
        let next_depth = depth.checked_add(1).ok_or(ValueError::MaxDepthReached)?;
        let mut push = |child| work.push((child, next_depth));
        match child {
            OpaqueChild::Owned(OwnedValue::Object(values)) => {
                values.iter().for_each(|value| push(value.into()));
            }
            OpaqueChild::Owned(OwnedValue::Map(map)) => {
                for (key, value) in map {
                    push(key.into());
                    push(value.into());
                }
            }
            OpaqueChild::Value(RuntimeValue::Object(values)) => {
                values.iter().for_each(|value| push(value.into()));
            }
            OpaqueChild::Value(RuntimeValue::Map(map)) => {
                for (key, value) in map.iter() {
                    push(key.into());
                    push(value.into());
                }
            }
            OpaqueChild::Owned(OwnedValue::Opaque(value)) => {
                value.inner().visit_children(&mut push)
            }
            OpaqueChild::Value(RuntimeValue::Opaque(value)) => {
                value.inner().visit_children(&mut push)
            }
            OpaqueChild::Opaque(value) => value.visit_children(&mut push),
            OpaqueChild::Owned(OwnedValue::Primitive(_) | OwnedValue::Bytes(_))
            | OpaqueChild::Value(RuntimeValue::Primitive(_) | RuntimeValue::Bytes(_)) => {}
            OpaqueChild::Pointer(_) => unreachable!(),
        }
    }

    Ok(deepest)
}
