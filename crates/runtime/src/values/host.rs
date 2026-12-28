use dyn_hash::DynHash;
use std::{any::Any, fmt::Debug};

use crate::{
    native::{
        r#async::{ChannelState, CondState, MutexState, WaitGroupState},
        collections::{HostHashMap, HostHashSet},
    },
    values::{GcObject, Value},
};

pub trait HostInner: Debug + Any + Send + DynHash {
    fn as_any(&self) -> &dyn Any;
    fn as_any_mut(&mut self) -> &mut dyn Any;
}

impl<T: Debug + Any + Send + DynHash> HostInner for T {
    fn as_any(&self) -> &dyn Any {
        self
    }

    fn as_any_mut(&mut self) -> &mut dyn Any {
        self
    }
}

dyn_hash::hash_trait_object!(HostInner);

pub struct GcHost {
    pub data: Box<dyn HostInner + Send>,
}

impl GcHost {
    pub fn new(data: impl HostInner + 'static) -> Self {
        GcHost {
            data: Box::new(data),
        }
    }

    pub fn alloc(self) -> *mut GcHost {
        let header = GcObject::Host(self).register();

        unsafe {
            let object = &mut (*header).inner;

            if let GcObject::Host(value) = object {
                value as *mut GcHost
            } else {
                std::ptr::null_mut()
            }
        }
    }

    pub fn downcast_ref<T: 'static>(ptr: *mut Self) -> Option<&'static T> {
        if ptr.is_null() {
            return None;
        }

        let host = unsafe { &*ptr };
        (*host.data).as_any().downcast_ref::<T>()
    }

    pub fn downcast_mut<T: 'static>(ptr: *mut Self) -> Option<&'static mut T> {
        if ptr.is_null() {
            return None;
        }

        let host = unsafe { &mut *ptr };
        (*host.data).as_any_mut().downcast_mut::<T>()
    }

    pub fn gc_refs(&self) -> Vec<Value> {
        let any = self.data.as_any();

        if let Some(state) = any.downcast_ref::<ChannelState>() {
            return state.gc_refs();
        }

        if let Some(state) = any.downcast_ref::<MutexState>() {
            return state.gc_refs();
        }

        if let Some(state) = any.downcast_ref::<WaitGroupState>() {
            return state.gc_refs();
        }

        if let Some(state) = any.downcast_ref::<CondState>() {
            return state.gc_refs();
        }

        if let Some(state) = any.downcast_ref::<HostHashMap>() {
            return state.gc_refs();
        }

        if let Some(state) = any.downcast_ref::<HostHashSet>() {
            return state.gc_refs();
        }

        Vec::new()
    }
}
