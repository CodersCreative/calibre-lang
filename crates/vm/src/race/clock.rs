// Loosely based on : https://crates.io/crates/vclock, mainly tried to simplify it and make it into a Vec

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub(crate) struct VectorClock {
    entries: Vec<(u64, u64)>,
}

impl VectorClock {
    pub(crate) fn get(&self, actor: u64) -> u64 {
        self.entries
            .iter()
            .find(|(id, _)| *id == actor)
            .map(|(_, clock)| *clock)
            .unwrap_or(0)
    }

    pub(crate) fn increment(&mut self, actor: u64) {
        match self.entries.iter_mut().find(|(id, _)| *id == actor) {
            Some((_, clock)) => *clock = clock.saturating_add(1),
            None => self.entries.push((actor, 1)),
        }

        self.entries.sort_unstable_by_key(|(id, _)| *id);
    }

    pub(crate) fn merge(&mut self, other: &Self) {
        for (actor, clock) in &other.entries {
            match self.entries.iter_mut().find(|(id, _)| id == actor) {
                Some((_, current)) => *current = (*current).max(*clock),
                None => self.entries.push((*actor, *clock)),
            }
        }

        self.entries.sort_unstable_by_key(|(id, _)| *id);
    }

    pub(crate) fn happens_before(&self, other: &Self) -> bool {
        self.entries
            .iter()
            .all(|(actor, clock)| other.get(*actor) >= *clock)
    }

    pub(crate) fn concurrent_with(&self, other: &Self) -> bool {
        !self.happens_before(other) && !other.happens_before(self)
    }
}
