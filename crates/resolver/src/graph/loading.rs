//! Adapt the callback-based Resolver API into a load result that crosses threads.
//!
//! Preserve callback order, descriptions, and the selected handler result without
//! moving the real handler or its database to a worker. Events are replayed when
//! the result is applied, not streamed from the worker.

use crate::{ResolutionHandler, Resolver};

// Capture the entire callback stream, including the description supplied by the
// resolver. Returning the action index lets us replay even resolvers that call
// handle_resolution more than once and return one of those handler results.
enum CapturedAction<NR: Resolver> {
    Diagnostic(NR::Diagnostic),
    Event(NR::Event),
    Error(NR::Description, NR::Error),
    Resource(NR::Description, NR::Resource),
}

struct CaptureHandler<NR: Resolver> {
    actions: Vec<CapturedAction<NR>>,
}

impl<NR: Resolver> ResolutionHandler<NR> for CaptureHandler<NR>
where
    NR::Description: Clone,
{
    type Item = usize;

    fn on_resolution_diagnostic(&mut self, diagnostic: NR::Diagnostic) {
        self.actions.push(CapturedAction::Diagnostic(diagnostic));
    }

    fn on_resolution_event(&mut self, event: NR::Event) {
        self.actions.push(CapturedAction::Event(event));
    }

    fn on_resolution_error(&mut self, description: &NR::Description, error: NR::Error) {
        self.actions
            .push(CapturedAction::Error(description.clone(), error));
    }

    fn handle_resolution(
        &mut self,
        description: &NR::Description,
        resource: NR::Resource,
    ) -> usize {
        let index = self.actions.len();
        self.actions
            .push(CapturedAction::Resource(description.clone(), resource));
        index
    }
}

pub(super) struct LoadedNode<NR: Resolver> {
    pub(super) description: NR::Description,
    resolution: Result<usize, NR::Error>,
    actions: Vec<CapturedAction<NR>>,
}

impl<NR: Resolver> LoadedNode<NR> {
    /// Run only resource loading on the worker; database/graph handlers run later.
    pub(super) fn load(resolver: &mut NR, description: NR::Description) -> Self
    where
        NR::Description: Clone,
    {
        let mut capture = CaptureHandler {
            actions: Vec::new(),
        };
        let resolution = resolver.resolve(&mut capture, &description);
        Self {
            description,
            resolution,
            actions: capture.actions,
        }
    }

    pub(super) fn apply<H: ResolutionHandler<NR>>(
        self,
        handler: &mut H,
    ) -> Result<H::Item, NR::Error> {
        let mut selected = None;
        for (index, action) in self.actions.into_iter().enumerate() {
            match action {
                CapturedAction::Diagnostic(diagnostic) => {
                    handler.on_resolution_diagnostic(diagnostic)
                }
                CapturedAction::Event(event) => handler.on_resolution_event(event),
                CapturedAction::Error(description, error) => {
                    handler.on_resolution_error(&description, error)
                }
                CapturedAction::Resource(description, resource) => {
                    let item = handler.handle_resolution(&description, resource);
                    if self
                        .resolution
                        .as_ref()
                        .is_ok_and(|selected| *selected == index)
                    {
                        selected = Some(item);
                    }
                }
            }
        }
        self.resolution
            .map(|_| selected.expect("resolver returned an unknown handler result"))
    }
}
