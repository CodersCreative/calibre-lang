use super::{RaceAccessKind, RaceObjectKey, state::RaceActor};
use crate::race::clock::VectorClock;
use std::fmt::{self, Display};

#[derive(Clone, Debug)]
pub(crate) struct RaceReport {
    pub(crate) object: RaceObjectKey,
    pub(crate) current_actor: RaceActor,
    pub(crate) current_kind: RaceAccessKind,
    pub(crate) current_clock: VectorClock,
    pub(crate) previous_actor: RaceActor,
    pub(crate) previous_kind: RaceAccessKind,
    pub(crate) previous_clock: VectorClock,
}

impl Display for RaceReport {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "WARNING: DATA RACE")?;

        writeln!(
            f,
            "\t{} by {} at {:#x}",
            self.current_kind, self.current_actor.label, self.object.address
        )?;

        writeln!(
            f,
            "\t{} by {} at {:#x}",
            self.previous_kind, self.previous_actor.label, self.object.address
        )?;

        writeln!(f, "\tobject kind: {:?}", self.object.kind)?;
        writeln!(f, "\tcurrent clock: {:?}", self.current_clock)?;
        write!(f, "\tprevious clock: {:?}", self.previous_clock)
    }
}
