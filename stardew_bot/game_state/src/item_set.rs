use std::collections::HashMap;

use crate::{Item, ItemId, ItemOrItemRef};

pub trait ItemSet: Sized {
    fn iter_item_set(self) -> impl Iterator<Item: ItemOrItemRef>;

    /// Collect the iterator into a lookup of the number of each item
    /// available.  Items with different qualities are collected under
    /// separate entries.
    fn item_counts(self) -> HashMap<ItemId, usize> {
        let mut counts = HashMap::new();
        for item in self.iter_item_set() {
            if let Some(prev) = counts.get_mut(item.item_id_ref()) {
                *prev += item.count();
            } else {
                let count = item.count();
                counts.insert(item.item_id(), count);
            }
        }

        counts
    }

    fn sum_item_count(self, id: &ItemId) -> usize {
        self.iter_item_set()
            .filter(|item| item.item_id_ref() == id)
            .map(|item| item.count())
            .sum()
    }
}

impl ItemSet for Item {
    fn iter_item_set(self) -> impl Iterator<Item: ItemOrItemRef> {
        std::iter::once(self)
    }
}

impl ItemSet for ItemId {
    fn iter_item_set(self) -> impl Iterator<Item: ItemOrItemRef> {
        std::iter::once((self, 1))
    }
}

impl<Iter, IterItem> ItemSet for Iter
where
    Iter: IntoIterator<Item = IterItem>,
    IterItem: ItemOrItemRef,
{
    fn iter_item_set(self) -> impl Iterator<Item: ItemOrItemRef> {
        self.into_iter()
    }
}
