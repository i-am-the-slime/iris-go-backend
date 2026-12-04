const RED_ZONE: usize = 32 * 1024 * 1024;
const SEGMENT: usize = 256 * 1024 * 1024;

#[inline(always)]
pub fn guarded<R>(work: impl FnOnce() -> R) -> R {
    segments::guarded(work)
}

psm::psm_stack_manipulation! {
    yes {
        #[cfg(unix)]
        mod segments {
            use std::cell::{Cell, RefCell};
            use std::panic::{AssertUnwindSafe, catch_unwind, resume_unwind};

            use super::{RED_ZONE, SEGMENT};

            const SPARE_SEGMENTS: usize = 2;

            const UNKNOWN: usize = usize::MAX;

            thread_local! {
                static LIMIT: Cell<usize> = const { Cell::new(UNKNOWN) };
                static SPARE: RefCell<Vec<Segment>> = const { RefCell::new(Vec::new()) };
            }

            #[inline(always)]
            pub(super) fn guarded<R>(work: impl FnOnce() -> R) -> R {
                if remaining(LIMIT.get()) >= RED_ZONE { work() } else { short_of_stack(work) }
            }

            #[inline(always)]
            fn remaining(limit: usize) -> usize {
                let marker = 0u8;
                let pointer = std::hint::black_box(&marker) as *const u8 as usize;
                pointer.saturating_sub(limit)
            }

            #[cold]
            #[inline(never)]
            fn short_of_stack<R>(work: impl FnOnce() -> R) -> R {
                if LIMIT.get() == UNKNOWN {
                    LIMIT.set(thread_limit());
                    if remaining(LIMIT.get()) >= RED_ZONE {
                        return work();
                    }
                }
                on_spare_segment(work)
            }

            fn thread_limit() -> usize {
                let pointer = psm::stack_pointer() as usize;
                match stacker::remaining_stack() {
                    Some(remaining) => pointer.saturating_sub(remaining),
                    None => 0,
                }
            }

            fn on_spare_segment<R>(work: impl FnOnce() -> R) -> R {
                let segment = SPARE.with(|spare| spare.borrow_mut().pop());
                let segment = segment.unwrap_or_else(Segment::new);
                let enclosing = LIMIT.replace(segment.base as usize);
                let mut work = Some(work);
                let mut result = None;
                let panic = unsafe {
                    psm::on_stack(segment.base, SEGMENT, || {
                        let run = AssertUnwindSafe(|| result = work.take().map(|work| work()));
                        catch_unwind(run).err()
                    })
                };
                LIMIT.set(enclosing);
                SPARE.with(|spare| {
                    let mut spare = spare.borrow_mut();
                    if spare.len() < SPARE_SEGMENTS {
                        spare.push(segment);
                    }
                });
                if let Some(panic) = panic {
                    resume_unwind(panic);
                }
                result.expect("invariant violated: work on a segment did not finish")
            }

            struct Segment {
                mapping: *mut libc::c_void,
                length: usize,
                base: *mut u8,
            }

            impl Segment {
                fn new() -> Segment {
                    let page = unsafe { libc::sysconf(libc::_SC_PAGESIZE) } as usize;
                    let length = SEGMENT + 2 * page;
                    let protection = libc::PROT_READ | libc::PROT_WRITE;
                    #[cfg(target_os = "linux")]
                    let flags = libc::MAP_PRIVATE | libc::MAP_ANON | libc::MAP_NORESERVE;
                    #[cfg(not(target_os = "linux"))]
                    let flags = libc::MAP_PRIVATE | libc::MAP_ANON;
                    let mapping =
                        unsafe { libc::mmap(std::ptr::null_mut(), length, protection, flags, -1, 0) };
                    assert_ne!(mapping, libc::MAP_FAILED, "{}", std::io::Error::last_os_error());
                    let base = unsafe { mapping.cast::<u8>().add(page) };
                    let guard_below = unsafe { libc::mprotect(mapping, page, libc::PROT_NONE) };
                    let above = unsafe { base.add(SEGMENT) }.cast();
                    let guard_above = unsafe { libc::mprotect(above, page, libc::PROT_NONE) };
                    assert!(guard_below == 0 && guard_above == 0, "{}", std::io::Error::last_os_error());
                    Segment { mapping, length, base }
                }
            }

            impl Drop for Segment {
                fn drop(&mut self) {
                    unsafe { libc::munmap(self.mapping, self.length) };
                }
            }
        }

        #[cfg(not(unix))]
        mod segments {
            pub(super) fn guarded<R>(work: impl FnOnce() -> R) -> R {
                stacker::maybe_grow(super::RED_ZONE, super::SEGMENT, work)
            }
        }
    }

    no {
        mod segments {
            pub(super) fn guarded<R>(work: impl FnOnce() -> R) -> R {
                stacker::maybe_grow(super::RED_ZONE, super::SEGMENT, work)
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::guarded;

    fn depth(remaining: u64) -> u64 {
        let padding = std::hint::black_box([0u8; 512]);
        match remaining {
            0 => u64::from(padding[0]),
            _ => guarded(|| depth(remaining - 1)) + 1,
        }
    }

    fn on_small_thread<R: Send + 'static>(work: impl FnOnce() -> R + Send + 'static) -> R {
        let thread = std::thread::Builder::new().stack_size(256 * 1024).spawn(work);
        thread.expect("failed to spawn small-stack thread").join().unwrap()
    }

    #[test]
    fn recursion_far_deeper_than_the_thread_stack_finishes() {
        assert_eq!(on_small_thread(|| depth(200_000)), 200_000);
    }

    #[test]
    fn recursion_that_crosses_segments_many_times_finishes() {
        let total = on_small_thread(|| (0..2_000).map(|_| depth(3_000)).sum::<u64>());
        assert_eq!(total, 2_000 * 3_000);
    }

    #[test]
    fn a_panic_deep_in_a_segment_reaches_the_caller() {
        let caught = on_small_thread(|| {
            std::panic::catch_unwind(|| {
                fn failing(remaining: u64) -> u64 {
                    match remaining {
                        0 => panic!("deep"),
                        _ => guarded(|| failing(remaining - 1)) + 1,
                    }
                }
                failing(50_000)
            })
        });
        assert!(caught.is_err());
        assert_eq!(on_small_thread(|| depth(50_000)), 50_000);
    }
}
