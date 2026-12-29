//! Bind an exported event queue to ordered delivery after Bevy returns.
use crate::app::BevyApp;
use crate::data::config::DataTransferConfig;
use crate::export::queues::{ExportQueue, QueueBinding, snapshot_batch_to_dtos};
use crate::updates::dispatcher::UpdateDispatcher;
use crate::updates::occurrences::OccurrenceStream;
use crate::updates::subscriptions::{ExportValue, UpdateSubscription};
use godot::builtin::{Array, Variant};
use godot::classes::Node;
use godot::meta::ToGodot;
use godot::obj::Gd;
use godot_apis::updates::{UpdatePayload, UpdateReceiver};
use std::rc::Rc;

struct QueueBatch<C: DataTransferConfig>(Vec<C::Snapshot>);
impl<C: DataTransferConfig> Clone for QueueBatch<C> {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}
impl<C: DataTransferConfig + 'static> ExportValue for QueueBatch<C> {
    const NAME: &'static str = "queued occurrences";
}
impl<C: DataTransferConfig + 'static> UpdatePayload for QueueBatch<C> {
    type Fields = (Vec<C::Snapshot>,);
    fn into_fields(self) -> Self::Fields {
        (self.0,)
    }
    fn write_arguments(&self, arguments: &mut Array<Variant>) {
        arguments.clear();
        arguments.push(&snapshot_batch_to_dtos(self.0.clone()).to_variant());
    }
}

/// Runtime shared by every generated event queue; no event-specific behavior lives here.
pub struct QueueSource<C: DataTransferConfig + 'static> {
    stream: Rc<OccurrenceStream<QueueBatch<C>>>,
    binding: QueueBinding<C::Snapshot>,
}

impl<C: DataTransferConfig + 'static> QueueSource<C> {
    pub fn bind(mut app: Gd<BevyApp>) -> Option<Self> {
        if !app.is_instance_valid() || !app.bind().is_initialized() {
            return None;
        }
        let mut dispatcher = UpdateDispatcher::resolve(&app.clone().upcast())?;
        let stream = dispatcher.bind_mut().occurrence_stream();
        let pending = Rc::downgrade(&stream);
        let mut host = app.bind_mut();
        let mut queue = host.get_app_mut()?.world_mut()
            .get_non_send_mut::<ExportQueue<C::Snapshot, C>>()?;
        let binding = queue.bind(&mut dispatcher.bind_mut(), move |values| {
            if let Some(stream) = pending.upgrade() {
                stream.push(QueueBatch::<C>(values));
            }
        });
        Some(Self { stream, binding })
    }

    pub fn subscribe(
        &self,
        owner: Gd<Node>,
        receiver: Gd<UpdateReceiver>,
    ) -> Option<Gd<UpdateSubscription>> {
        self.stream.subscribe(owner, receiver)
    }

    pub fn is_attached(&self) -> bool {
        self.binding.is_attached()
    }
}

impl<C: DataTransferConfig + 'static> Drop for QueueSource<C> {
    fn drop(&mut self) {
        self.stream.clear();
    }
}
