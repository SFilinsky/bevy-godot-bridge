//! Bevy stores the tracing ID with each system. Reuse it to find the timer
//! without looking up name and type metadata for each execution.

use super::{AppScopeId, CURRENT_APP_SCOPE_ID, GLOBAL_APP_SCOPE_ID, SystemSpan, classify};
use std::time::Instant;
use std::{cell::RefCell, sync::Mutex};
use tracing::{
    Event, Id, Metadata, Subscriber,
    span::{Attributes, Record},
};

// Bevy creates a span once and enters it every time a system runs. Store its
// metadata directly by ID. Recycling closed IDs bounds storage by live spans.
#[derive(Default)]
pub(super) struct TimingSubscriber(Mutex<Spans>);

#[derive(Default)]
struct Spans {
    entries: Vec<SpanEntry>,
    free: Vec<usize>,
}

struct SpanEntry {
    references: usize,
    owner: AppScopeId,
    timer: Option<SystemSpan>,
}

fn slot(id: &Id) -> usize {
    id.into_u64() as usize - 1
}

thread_local! {
    // A worker can enter a nested schedule, or the same span as another worker.
    static STARTS: RefCell<Vec<(Id, Instant, AppScopeId)>> =
        const { RefCell::new(Vec::new()) };
}

impl Subscriber for TimingSubscriber {
    fn enabled(&self, meta: &Metadata<'_>) -> bool {
        meta.is_span() && matches!(meta.name(), "system" | "schedule")
    }

    fn new_span(&self, attrs: &Attributes<'_>) -> Id {
        let entry = SpanEntry {
            references: 1,
            owner: CURRENT_APP_SCOPE_ID.get(),
            timer: classify(attrs),
        };
        let mut spans = self.0.lock().unwrap();
        let index = if let Some(index) = spans.free.pop() {
            spans.entries[index] = entry;
            index
        } else {
            spans.entries.push(entry);
            spans.entries.len() - 1
        };
        Id::from_u64(index as u64 + 1)
    }

    fn clone_span(&self, id: &Id) -> Id {
        self.0.lock().unwrap().entries[slot(id)].references += 1;
        id.clone()
    }

    fn try_close(&self, id: Id) -> bool {
        let mut spans = self.0.lock().unwrap();
        let entry = &mut spans.entries[slot(&id)];
        entry.references -= 1;
        if entry.references > 0 {
            return false;
        }
        entry.timer = None;
        spans.free.push(slot(&id));
        true
    }

    fn record(&self, _: &Id, _: &Record<'_>) {}
    fn record_follows_from(&self, _: &Id, _: &Id) {}
    fn event(&self, _: &Event<'_>) {}

    fn enter(&self, id: &Id) {
        STARTS.with_borrow_mut(|stack| {
            stack.push((
                id.clone(),
                Instant::now(),
                CURRENT_APP_SCOPE_ID.get(),
            ))
        });
    }

    fn exit(&self, id: &Id) {
        let now = Instant::now();
        let Some((_, start, scope_id)) = STARTS.with_borrow_mut(|stack| {
            let index = stack.iter().rposition(|v| &v.0 == id)?;
            Some(stack.remove(index))
        }) else {
            return;
        };
        let mut spans = self.0.lock().unwrap();
        // A cloned span can run on a task thread without a match context.
        // Prefer the executing match, then the match that created the span.
        let entry = &mut spans.entries[slot(id)];
        if let Some(timer) = &mut entry.timer {
            let scope = if scope_id == GLOBAL_APP_SCOPE_ID { entry.owner } else { scope_id };
            timer.finish(start, scope, now);
        }
    }
}
