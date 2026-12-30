//! Storage a foreign handle grows for the Hew code that drives it.
//!
//! A deque or protobuf message keeps its storage in host memory that no value
//! descriptor reaches. The actor whose code grows it pays for the handle's
//! whole retained size, from the growth until the handle shrinks, is freed or
//! is grown by another actor, which then takes over the charge.

use super::{current_owner, BudgetExceeded, ManagedStorage, ResizeError, ValueOwner};

/// The account a foreign handle's storage is charged to, and how much.
#[derive(Debug, Default)]
pub struct ForeignCharge {
    owner: Option<ValueOwner>,
    bytes: u64,
}

impl ForeignCharge {
    /// Charge `bytes` of storage at `identity` to the running code's account,
    /// before the handle grows to that size.
    ///
    /// # Errors
    /// Returns the account's refusal; the previous charge stays in place.
    pub fn resize(&mut self, identity: usize, bytes: u64) -> Result<(), BudgetExceeded> {
        let current = current_owner();
        if let (Some(old), Some(new)) = (&self.owner, &current) {
            if old.same_account(new) {
                if bytes == self.bytes {
                    return Ok(());
                }
                if bytes != 0 {
                    let storage = ManagedStorage {
                        identity,
                        bytes: self.bytes,
                    };
                    match old.prepare_resize(storage, bytes) {
                        Ok(permit) => permit.commit(identity),
                        Err(ResizeError::Exceeded(refusal)) => return Err(refusal),
                        Err(ResizeError::SharedStorage) => {
                            unreachable!("a foreign charge has one reference")
                        }
                    }
                    self.bytes = bytes;
                    return Ok(());
                }
            }
        }
        let acquired = match &current {
            Some(owner) if bytes != 0 => {
                Some(owner.acquire(&[ManagedStorage { identity, bytes }])?)
            }
            _ => None,
        };
        self.release(identity);
        if let Some(acquired) = acquired {
            acquired.commit();
            self.owner = current;
            self.bytes = bytes;
        }
        Ok(())
    }

    /// End the charge, when the handle is freed.
    pub fn release(&mut self, identity: usize) {
        if let Some(owner) = self.owner.take() {
            owner.release(&[ManagedStorage {
                identity,
                bytes: self.bytes,
            }]);
        }
        self.bytes = 0;
    }
}

#[cfg(test)]
mod tests {
    use super::super::with_value_owner;
    use super::*;

    #[test]
    fn unbounded_code_carries_no_charge() {
        let mut charge = ForeignCharge::default();
        charge.resize(0x10, 64).unwrap();
        assert!(charge.owner.is_none());
        charge.release(0x10);
    }

    #[test]
    fn growth_is_charged_to_the_grower_until_release() {
        let owner = ValueOwner::new(Some(100));
        let mut charge = ForeignCharge::default();
        with_value_owner(&Some(owner.clone()), || {
            charge.resize(0x10, 32).unwrap();
            assert_eq!(owner.live_bytes(), 32);
            charge.resize(0x10, 96).unwrap();
            assert_eq!(owner.live_bytes(), 96);
            assert!(charge.resize(0x10, 128).is_err());
            assert_eq!(owner.live_bytes(), 96, "a refusal keeps the charge");
        });
        let other = ValueOwner::new(Some(1000));
        with_value_owner(&Some(other.clone()), || charge.resize(0x10, 128).unwrap());
        assert_eq!(owner.live_bytes(), 0, "the next grower takes the charge");
        assert_eq!(other.live_bytes(), 128);
        charge.release(0x10);
        assert_eq!(other.live_bytes(), 0);
    }
}
