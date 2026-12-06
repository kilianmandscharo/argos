const std = @import("std");

pub const debug_parser = false;
pub const debug_compiler = false;
pub const debug_disassemble = false;
pub const debug_type_checker = false;

pub const debug_trace_execution = false;
pub const frames_max = 1000;
pub const stack_max = std.math.maxInt(u8) * frames_max;

pub const debug_stress_gc = true;
pub const debug_log_gc = false;
pub const gc_heap_grow_factor = 2;

pub const stack_trace_on_error = false;
pub const vm_test_mode = true;
pub const log_execution_time = false;
pub const string_interning_threshold = 40;
