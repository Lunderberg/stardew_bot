use crate::{Item, ItemId};

pub trait ItemOrItemRef {
    fn item(self) -> Item
    where
        Self: Sized,
    {
        let count = self.count();
        self.item_id().with_count(count)
    }
    fn item_id(self) -> ItemId;
    fn item_id_ref(&self) -> &ItemId;
    fn count(&self) -> usize;
}

impl ItemOrItemRef for Item {
    fn item(self) -> Item {
        self
    }
    fn item_id(self) -> ItemId {
        self.id
    }
    fn item_id_ref(&self) -> &ItemId {
        &self.id
    }
    fn count(&self) -> usize {
        self.count
    }
}

impl ItemOrItemRef for &Item {
    fn item_id(self) -> ItemId {
        self.id.clone()
    }
    fn item_id_ref(&self) -> &ItemId {
        &self.id
    }
    fn count(&self) -> usize {
        self.count
    }
}

impl ItemOrItemRef for ItemId {
    fn item_id(self) -> ItemId {
        self
    }
    fn item_id_ref(&self) -> &ItemId {
        self
    }
    fn count(&self) -> usize {
        1
    }
}

impl ItemOrItemRef for &ItemId {
    fn item_id(self) -> ItemId {
        self.clone()
    }
    fn item_id_ref(&self) -> &ItemId {
        self
    }
    fn count(&self) -> usize {
        1
    }
}

impl ItemOrItemRef for (&ItemId, usize) {
    fn item_id(self) -> ItemId {
        self.0.clone()
    }

    fn item_id_ref(&self) -> &ItemId {
        self.0
    }

    fn count(&self) -> usize {
        self.1
    }
}

impl ItemOrItemRef for (ItemId, usize) {
    fn item_id(self) -> ItemId {
        self.0
    }

    fn item_id_ref(&self) -> &ItemId {
        &self.0
    }

    fn count(&self) -> usize {
        self.1
    }
}
