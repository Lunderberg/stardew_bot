use game_state::{Equipment, GameState, Item, ItemCategory, ItemId};

use crate::{
    Error, GameAction, MenuCloser,
    bot_logic::{ActionCollector, BotGoal, BotGoalResult},
};

pub struct EquipGear {
    /// Preferred left ring.  If None, will select the best available
    /// from inventory.
    left_ring: Option<ItemId>,

    /// Preferred right ring.  If None, will select the best available
    /// from inventory.
    right_ring: Option<ItemId>,

    /// Preferred boots.  If None, will select the best available
    /// from inventory.
    boots: Option<ItemId>,
}

#[derive(Debug, Clone, Copy)]
enum Step {
    StoreHeldItem(usize),
    Unequip(EquipmentSlot),
    Equip(EquipmentSlot),
    GrabFromInventory(usize),
}

#[derive(Debug, Clone, Copy)]
enum EquipmentSlot {
    LeftRing,
    RightRing,
    Boots,
}

impl EquipmentSlot {
    const VALUES: [Self; 3] = [Self::LeftRing, Self::RightRing, Self::Boots];

    fn current_item<'a>(&self, equipment: &'a Equipment) -> Option<&'a Item> {
        match self {
            EquipmentSlot::LeftRing => equipment.left_ring.as_ref(),
            EquipmentSlot::RightRing => equipment.right_ring.as_ref(),
            EquipmentSlot::Boots => equipment.boots.as_ref(),
        }
    }
}

impl EquipGear {
    pub fn new() -> Self {
        Self {
            left_ring: None,
            right_ring: None,
            boots: None,
        }
    }

    pub fn is_completed(&self, game_state: &GameState) -> bool {
        self.next_step(game_state).is_none()
    }

    fn next_step(&self, game_state: &GameState) -> Option<Step> {
        let player = &game_state.player;
        let equipment = &player.equipment;

        let held = game_state
            .pause_menu()
            .and_then(|menu| menu.inventory_page())
            .and_then(|page| page.held_item.as_ref())
            .map(|item| &item.id);

        for slot in EquipmentSlot::VALUES {
            let preferred = self.preferred_item(game_state, slot);
            let current = slot.current_item(equipment);
            if preferred == current.map(|item| &item.id) {
                continue;
            }

            if held == preferred {
                return Some(Step::Equip(slot));
            }

            if let Some(grab_item) = player
                .inventory
                .iter_filled_slots()
                .find(|(_, item)| Some(&item.id) == preferred)
                .map(|(inv_slot, _)| Step::GrabFromInventory(inv_slot))
            {
                return Some(grab_item);
            }

            if preferred.is_none() && held.is_none() {
                return Some(Step::Unequip(slot));
            }
        }

        if held.is_some() {
            let inv_slot = player.inventory.empty_slot().unwrap_or_else(|| {
                todo!("Handle case where equipment has nowhere to be placed")
            });
            return Some(Step::StoreHeldItem(inv_slot));
        }

        None
    }

    fn preferred_item<'a>(
        &'a self,
        game_state: &'a GameState,
        slot: EquipmentSlot,
    ) -> Option<&'a ItemId> {
        if let Some(configured) = match slot {
            EquipmentSlot::LeftRing => self.left_ring.as_ref(),
            EquipmentSlot::RightRing => self.right_ring.as_ref(),
            EquipmentSlot::Boots => self.boots.as_ref(),
        } {
            return Some(configured);
        }

        let category = match slot {
            EquipmentSlot::LeftRing | EquipmentSlot::RightRing => {
                ItemCategory::Ring
            }
            EquipmentSlot::Boots => ItemCategory::Boots,
        };

        let current = slot.current_item(&game_state.player.equipment);
        let held = game_state
            .pause_menu()
            .and_then(|menu| menu.inventory_page())
            .and_then(|page| page.held_item.as_ref());
        let inventory = game_state.player.inventory.iter_items();

        std::iter::empty()
            .chain(current)
            .chain(held)
            .chain(inventory)
            .filter(|item| item.category == Some(category))
            .map(|item| &item.id)
            .enumerate()
            .max_by_key(|(i, id)| {
                (id.bonus_magnetism_pixels(), std::cmp::Reverse(*i))
            })
            .map(|(_, id)| id)
    }
}

impl BotGoal for EquipGear {
    fn description(&self) -> std::borrow::Cow<'static, str> {
        "Equip gear".into()
    }

    fn apply(
        &mut self,
        game_state: &GameState,
        actions: &mut ActionCollector,
    ) -> Result<BotGoalResult, Error> {
        let Some(next_step) = self.next_step(game_state) else {
            let cleanup = MenuCloser::new();
            if !cleanup.is_completed(game_state) {
                return Ok(cleanup.into());
            }
            return Ok(BotGoalResult::Completed);
        };

        // Open the pause menu if needed
        let Some(menu) = game_state.pause_menu() else {
            if game_state.player.can_move {
                actions
                    .do_action(GameAction::ExitMenu)
                    .annotate("Open inventory");
            } else if game_state.menu.is_some() {
                return Ok(MenuCloser::new().into());
            }
            return Ok(BotGoalResult::InProgress);
        };

        // Navigate to the inventory page if needed
        let Some(page) = menu.inventory_page() else {
            actions
                .do_action(GameAction::MouseOverPixel(menu.tab_buttons[0]))
                .annotate("Mouse over inventory tab");
            actions
                .do_action(GameAction::LeftClick)
                .annotate("Left-click inventory tab");
            return Ok(BotGoalResult::InProgress);
        };

        let pixel = match next_step {
            Step::GrabFromInventory(inventory_slot)
            | Step::StoreHeldItem(inventory_slot) => {
                page.player_item_locations[inventory_slot]
            }
            Step::Unequip(equipment_slot) | Step::Equip(equipment_slot) => {
                let index = match equipment_slot {
                    EquipmentSlot::LeftRing => 0,
                    EquipmentSlot::RightRing => 1,
                    EquipmentSlot::Boots => 2,
                };
                page.equipment_icon_locations[index]
            }
        };

        actions
            .do_action(GameAction::MouseOverPixel(pixel))
            .annotate("Mouse over inventory slot");
        actions
            .do_action(GameAction::LeftClick)
            .annotate("Click inventory slot");

        Ok(BotGoalResult::InProgress)
    }
}
