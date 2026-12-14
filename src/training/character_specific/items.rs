// TODO!() There's some crazy pointer magic happening in this file, we should try to refactor to avoid that
use smash::app;
use smash::app::lua_bind::*;
use smash::app::ItemKind;
use smash::app::{ArticleOperationTarget, Item};
use smash::cpp::l2c_value::LuaConst;
use smash::lib::lua_const::*;

use crate::common::consts::*;
use crate::common::*;
use crate::training::mash;
use training_mod_sync::*;

pub static TURNIP_CHOSEN: RwLock<Option<u32>> = RwLock::new(None);
pub struct CharItem {
    pub fighter_kind: LuaConst,
    pub item_kind: Option<LuaConst>,
    pub article_kind: Option<LuaConst>,
    pub variation: Option<LuaConst>,
}

pub const ALL_CHAR_ITEMS: [CharItem; 45] = [
    CharItem {
        fighter_kind: FIGHTER_KIND_DIDDY,
        item_kind: None,
        article_kind: Some(FIGHTER_DIDDY_GENERATE_ARTICLE_ITEM_BANANA),
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_DIDDY,
        item_kind: Some(ITEM_KIND_DIDDYPEANUTS),
        article_kind: None,
        variation: None,
    },
    CharItem {
        // Robin Tome
        fighter_kind: FIGHTER_KIND_REFLET,
        item_kind: Some(ITEM_KIND_BOOK),
        article_kind: None,
        variation: None, // TODO: Look at the lua const ITEM_BOOK_STATUS_KIND_BEFORE_BORN
    },
    CharItem {
        // Robin Levin Sword
        fighter_kind: FIGHTER_KIND_REFLET,
        item_kind: Some(ITEM_KIND_THUNDERSWORD),
        article_kind: None,
        variation: None,
    },
    CharItem {
        // Banjo-Kazooie Grenade Egg
        fighter_kind: FIGHTER_KIND_BUDDY,
        item_kind: Some(ITEM_KIND_BUDDYBOMB),
        article_kind: None,
        variation: None,
    },
    CharItem {
        // Turnip
        fighter_kind: FIGHTER_KIND_DAISY,
        item_kind: None,
        article_kind: Some(FIGHTER_DAISY_GENERATE_ARTICLE_DAIKON),
        variation: Some(ITEM_VARIATION_DAISYDAIKON_1), // Smile
    },
    CharItem {
        // Turnip
        fighter_kind: FIGHTER_KIND_DAISY,
        item_kind: None,
        article_kind: Some(FIGHTER_DAISY_GENERATE_ARTICLE_DAIKON),
        variation: Some(ITEM_VARIATION_DAISYDAIKON_6), // Winky
    },
    CharItem {
        // Turnip
        fighter_kind: FIGHTER_KIND_DAISY,
        item_kind: None,
        article_kind: Some(FIGHTER_DAISY_GENERATE_ARTICLE_DAIKON),
        variation: Some(ITEM_VARIATION_DAISYDAIKON_7), // Dot-Eyes
    },
    CharItem {
        // Turnip
        fighter_kind: FIGHTER_KIND_DAISY,
        item_kind: None,
        article_kind: Some(FIGHTER_DAISY_GENERATE_ARTICLE_DAIKON),
        variation: Some(ITEM_VARIATION_DAISYDAIKON_8), // Stitch-face
    },
    CharItem {
        // Mr Saturn
        fighter_kind: FIGHTER_KIND_DAISY,
        item_kind: Some(ITEM_KIND_DOSEISAN),
        article_kind: None,
        variation: None,
    },
    CharItem {
        // Bob-omb
        fighter_kind: FIGHTER_KIND_DAISY,
        item_kind: Some(ITEM_KIND_BOMBHEI),
        article_kind: None,
        variation: Some(ITEM_VARIATION_BOMBHEI_NORMAL),
    },
    CharItem {
        // Sheik Sideb Bomb
        fighter_kind: FIGHTER_KIND_SHEIK,
        item_kind: Some(ITEM_KIND_EXPLOSIONBOMB),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_KROOL,
        item_kind: Some(ITEM_KIND_KROOLCROWN),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_LINK,
        item_kind: Some(ITEM_KIND_LINKBOMB),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_LINK,
        item_kind: Some(ITEM_KIND_LINKARROW),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_KOOPAJR,
        item_kind: Some(ITEM_KIND_MECHAKOOPA),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_ROCKMAN,
        item_kind: Some(ITEM_KIND_METALBLADE),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_PACMAN,
        item_kind: Some(ITEM_KIND_PACMANCHERRY),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_PACMAN,
        item_kind: Some(ITEM_KIND_PACMANSTRAWBERRY),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_PACMAN,
        item_kind: Some(ITEM_KIND_PACMANORANGE),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_PACMAN,
        item_kind: Some(ITEM_KIND_PACMANAPPLE),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_PACMAN,
        item_kind: Some(ITEM_KIND_PACMANMELON),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_PACMAN,
        item_kind: Some(ITEM_KIND_PACMANBOSS),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_PACMAN,
        item_kind: Some(ITEM_KIND_PACMANBELL),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_PACMAN,
        item_kind: Some(ITEM_KIND_PACMANKEY),
        article_kind: None,
        variation: None,
    },
    CharItem {
        // Turnip
        fighter_kind: FIGHTER_KIND_PEACH,
        item_kind: None,
        article_kind: Some(FIGHTER_PEACH_GENERATE_ARTICLE_DAIKON),
        variation: Some(ITEM_VARIATION_PEACHDAIKON_1), // Smile
    },
    CharItem {
        // Turnip
        fighter_kind: FIGHTER_KIND_PEACH,
        item_kind: None,
        article_kind: Some(FIGHTER_PEACH_GENERATE_ARTICLE_DAIKON),
        variation: Some(ITEM_VARIATION_PEACHDAIKON_6), // Winky
    },
    CharItem {
        // Turnip
        fighter_kind: FIGHTER_KIND_PEACH,
        item_kind: None,
        article_kind: Some(FIGHTER_PEACH_GENERATE_ARTICLE_DAIKON),
        variation: Some(ITEM_VARIATION_PEACHDAIKON_7), // Dot-Eyes
    },
    CharItem {
        // Turnip
        fighter_kind: FIGHTER_KIND_PEACH,
        item_kind: None,
        article_kind: Some(FIGHTER_PEACH_GENERATE_ARTICLE_DAIKON),
        variation: Some(ITEM_VARIATION_PEACHDAIKON_8), // Stitch-face
    },
    CharItem {
        // Mr Saturn
        fighter_kind: FIGHTER_KIND_PEACH,
        item_kind: Some(ITEM_KIND_DOSEISAN),
        article_kind: None,
        variation: None,
    },
    CharItem {
        // Bob-omb
        fighter_kind: FIGHTER_KIND_PEACH,
        item_kind: Some(ITEM_KIND_BOMBHEI),
        article_kind: None,
        variation: Some(ITEM_VARIATION_BOMBHEI_NORMAL),
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_RICHTER,
        item_kind: Some(ITEM_KIND_RICHTERHOLYWATER),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_ROBOT,
        item_kind: Some(ITEM_KIND_ROBOTGYRO),
        article_kind: None,
        variation: Some(ITEM_VARIATION_ROBOTGYRO_1P),
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_ROBOT,
        item_kind: Some(ITEM_KIND_ROBOTGYRO),
        article_kind: None,
        variation: Some(ITEM_VARIATION_ROBOTGYRO_2P),
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_ROBOT,
        item_kind: Some(ITEM_KIND_ROBOTGYRO),
        article_kind: None,
        variation: Some(ITEM_VARIATION_ROBOTGYRO_3P),
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_ROBOT,
        item_kind: Some(ITEM_KIND_ROBOTGYRO),
        article_kind: None,
        variation: Some(ITEM_VARIATION_ROBOTGYRO_4P),
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_ROBOT,
        item_kind: Some(ITEM_KIND_ROBOTGYRO),
        article_kind: None,
        variation: Some(ITEM_VARIATION_ROBOTGYRO_5P),
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_ROBOT,
        item_kind: Some(ITEM_KIND_ROBOTGYRO),
        article_kind: None,
        variation: Some(ITEM_VARIATION_ROBOTGYRO_6P),
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_ROBOT,
        item_kind: Some(ITEM_KIND_ROBOTGYRO),
        article_kind: None,
        variation: Some(ITEM_VARIATION_ROBOTGYRO_7P),
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_ROBOT,
        item_kind: Some(ITEM_KIND_ROBOTGYRO),
        article_kind: None,
        variation: Some(ITEM_VARIATION_ROBOTGYRO_8P),
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_SIMON,
        item_kind: Some(ITEM_KIND_SIMONHOLYWATER),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_SNAKE,
        item_kind: Some(ITEM_KIND_SNAKEGRENADE),
        article_kind: None,
        variation: None,
    },
    // CharItem {
    //     // Cardboard Box from Taunt
    //     fighter_kind: FIGHTER_KIND_SNAKE,
    //     item_kind: Some(ITEM_KIND_SNAKECBOX),
    //     article_kind: None,
    //     variation: None,
    // },
    CharItem {
        fighter_kind: FIGHTER_KIND_TOONLINK,
        item_kind: Some(ITEM_KIND_TOONLINKBOMB),
        article_kind: None,
        variation: None,
    },
    // CharItem {
    //     fighter_kind: FIGHTER_KIND_WARIO,
    //     item_kind: Some(ITEM_KIND_WARIOBIKE),
    //     // Pretty sure these other ones are just the bike parts
    //     // ITEM_KIND_WARIOBIKEA,
    //     // ITEM_KIND_WARIOBIKEB,
    //     // ITEM_KIND_WARIOBIKEC,
    //     // ITEM_KIND_WARIOBIKED,
    //     // ITEM_KIND_WARIOBIKEE,
    //     article_kind: None,
    //     variation: None,
    // },
    CharItem {
        // Villager Wood Chip
        fighter_kind: FIGHTER_KIND_MURABITO,
        item_kind: Some(ITEM_KIND_WOOD),
        article_kind: None,
        variation: None,
    },
    CharItem {
        fighter_kind: FIGHTER_KIND_YOUNGLINK,
        item_kind: Some(ITEM_KIND_YOUNGLINKBOMB),
        article_kind: None,
        variation: None,
    },
];

/// The battle object ids of every item in the match.
unsafe fn active_item_ids() -> Vec<u32> {
    let item_mgr = *(read(&ITEM_MANAGER_ADDR) as *mut *mut app::ItemManager);
    (0..ItemManager::get_num_of_active_item_all(item_mgr))
        .map(|index| ItemManager::get_active_item(item_mgr, index))
        .filter(|item| *item != 0)
        .map(|item| app::lua_bind::Item::get_battle_object_id(item as *mut Item) as u32)
        .collect()
}

/// The item that wasn't in the match when `before` was read. With doubles, more than one fighter can be holding one, and the game's
/// list of active items doesn't tell the newest apart by its place in it.
unsafe fn item_made_since(before: &[u32]) -> Option<*mut Item> {
    let item_mgr = *(read(&ITEM_MANAGER_ADDR) as *mut *mut app::ItemManager);
    (0..ItemManager::get_num_of_active_item_all(item_mgr))
        .map(|index| ItemManager::get_active_item(item_mgr, index))
        .filter(|item| *item != 0)
        .map(|item| item as *mut Item)
        .find(|item| !before.contains(&(app::lua_bind::Item::get_battle_object_id(*item) as u32)))
}

unsafe fn hold_new_item(module_accessor: *mut app::BattleObjectModuleAccessor, before: &[u32]) {
    if let Some(item) = item_made_since(before) {
        ItemModule::have_item_instance(module_accessor, item, 0, false, false, false, false);
    }
}

/// Gives `player_module_accessor`'s fighter `item`, made by that fighter if it's one of its own and by `cpu_module_accessor`'s otherwise.
unsafe fn give_item(
    player_module_accessor: *mut app::BattleObjectModuleAccessor,
    cpu_module_accessor: *mut app::BattleObjectModuleAccessor,
    player_fighter_kind: i32,
    item: &CharItem,
) {
    // Now we make sure the module_accessor we use to generate the item/article is the correct character
    let generator_module_accessor = if item.fighter_kind == player_fighter_kind {
        player_module_accessor
    } else {
        cpu_module_accessor
    };
    let before = active_item_ids();
    let variation = item.variation.as_ref().map(|v| **v).unwrap_or(0);
    if let Some(item_kind) = item.item_kind.as_ref() {
        let item_kind = **item_kind;
        // For Link, use special article generation to link the bomb for detonation
        if item_kind == *ITEM_KIND_LINKBOMB {
            ArticleModule::generate_article_have_item(
                generator_module_accessor,
                *FIGHTER_LINK_GENERATE_ARTICLE_LINKBOMB,
                *FIGHTER_HAVE_ITEM_WORK_MAIN,
                smash::phx::Hash40::new("invalid"),
            );
            if player_fighter_kind != *FIGHTER_KIND_LINK {
                ItemModule::drop_item(cpu_module_accessor, 0.0, 0.0, 0);
                //ItemModule::eject_have_item(cpu_module_accessor, 0, false, false);
                hold_new_item(player_module_accessor, &before);
            }
        } else {
            ItemModule::have_item(
                player_module_accessor,
                ItemKind(item_kind),
                variation,
                0,
                false,
                false,
            );
        }
    }

    if let Some(article_kind) = item.article_kind.as_ref() {
        assign(
            &TURNIP_CHOSEN,
            if [*ITEM_VARIATION_PEACHDAIKON_8, *ITEM_VARIATION_DAISYDAIKON_8].contains(&variation) {
                Some(8)
            } else if [*ITEM_VARIATION_PEACHDAIKON_7, *ITEM_VARIATION_DAISYDAIKON_7]
                .contains(&variation)
            {
                Some(7)
            } else if [*ITEM_VARIATION_PEACHDAIKON_6, *ITEM_VARIATION_DAISYDAIKON_6]
                .contains(&variation)
            {
                Some(6)
            } else if [*ITEM_VARIATION_PEACHDAIKON_1, *ITEM_VARIATION_DAISYDAIKON_1]
                .contains(&variation)
            {
                Some(1)
            } else {
                None
            },
        );

        let article_kind = **article_kind;
        if article_kind == FIGHTER_DIDDY_GENERATE_ARTICLE_ITEM_BANANA {
            ArticleModule::generate_article_have_item(
                generator_module_accessor,
                *FIGHTER_DIDDY_GENERATE_ARTICLE_ITEM_BANANA,
                *FIGHTER_HAVE_ITEM_WORK_MAIN,
                smash::phx::Hash40::new("invalid"),
            );
            WorkModule::on_flag(
                generator_module_accessor,
                *FIGHTER_DIDDY_STATUS_SPECIAL_LW_FLAG_ITEM_THROW,
            );
            ArticleModule::shoot(
                generator_module_accessor,
                *FIGHTER_DIDDY_GENERATE_ARTICLE_ITEM_BANANA,
                ArticleOperationTarget(*ARTICLE_OPE_TARGET_ALL),
                false,
            );
        } else {
            ArticleModule::generate_article(generator_module_accessor, article_kind, false, 0);
        }
        // Transfer the item to the player. A fighter making its own item has nothing to drop.
        if cpu_module_accessor != player_module_accessor {
            ItemModule::drop_item(cpu_module_accessor, 0.0, 0.0, 0);
        }
        hold_new_item(player_module_accessor, &before);
        assign(&TURNIP_CHOSEN, None);
    }
}

unsafe fn apply_single_item(player_fighter_kind: i32, item: &CharItem) {
    let player_module_accessor = try_get_module_accessor(FighterId::Player)
        .expect("Could not get player module accessor in apply_single_item");
    let cpu_module_accessor = try_get_module_accessor(FighterId::CPU)
        .expect("Could not get CPU module accessor in apply_single_item");
    give_item(player_module_accessor, cpu_module_accessor, player_fighter_kind, item);
}

/// Gives a fighter its own `variation`th item, if it has that many: the Held Item row, for P2 to P4.
pub unsafe fn give_own_item(module_accessor: *mut app::BattleObjectModuleAccessor, variation: usize) {
    let fighter_kind = app::utility::get_kind(&mut *module_accessor);
    if let Some(item) = ALL_CHAR_ITEMS.iter().filter(|item| fighter_kind == item.fighter_kind).nth(variation) {
        give_item(module_accessor, module_accessor, fighter_kind, item);
    }
}

pub unsafe fn apply_item(character_item: CharacterItem) {
    let player_module_accessor = try_get_module_accessor(FighterId::Player)
        .expect("Could not get player module accessor in apply_item");
    let cpu_module_accessor = try_get_module_accessor(FighterId::CPU)
        .expect("Could not get CPU module accessor in apply_item");
    let player_fighter_kind = app::utility::get_kind(&mut *player_module_accessor);
    let cpu_fighter_kind = app::utility::get_kind(&mut *cpu_module_accessor);
    let character_item_num = character_item.as_idx();
    let (item_fighter_kind, variation_idx) =
        if character_item_num <= CharacterItem::PLAYER_VARIATION_8.as_idx() {
            (
                player_fighter_kind,
                (character_item_num - CharacterItem::PLAYER_VARIATION_1.as_idx()),
            )
        } else {
            (
                cpu_fighter_kind,
                (character_item_num - CharacterItem::CPU_VARIATION_1.as_idx()),
            )
        };
    if let Some(item) = ALL_CHAR_ITEMS
        .iter()
        .filter(|item| item_fighter_kind == item.fighter_kind)
        .nth(variation_idx)
    {
        apply_single_item(player_fighter_kind, item)
    }
    mash::clear_queue();
}

macro_rules! daikon_replace {
    ($caps_char: ident, $char:ident, $num:literal) => {
        paste::paste! {
            extern "C" {
                #[link_name = "\u{1}_ZN3app11" $char "daikon31" $caps_char "_" $caps_char "DAIKON_DAIKON_" $num "_PROBEv"]
                pub fn [<$char daikon_ $num _prob>]() -> f32;
            }

            #[skyline::hook(replace = [<$char daikon_ $num _prob>])]
            pub unsafe fn [<dtm_handle_ $char daikon_ $num _prob>]() -> f32 {
                let orig = original!()();
                if is_training_mode() {
                    let turnip_chosen = read(&TURNIP_CHOSEN);
                    if turnip_chosen == Some($num) {
                        return 58.0;
                    } else if turnip_chosen != None {
                        return 0.0;
                    }
                }

                orig
            }
        }
    };
}

daikon_replace!(PEACH, peach, 8);
daikon_replace!(PEACH, peach, 7);
daikon_replace!(PEACH, peach, 6);
daikon_replace!(PEACH, peach, 5);
daikon_replace!(PEACH, peach, 4);
daikon_replace!(PEACH, peach, 3);
daikon_replace!(PEACH, peach, 2);
daikon_replace!(PEACH, peach, 1);
daikon_replace!(DAISY, daisy, 8);
daikon_replace!(DAISY, daisy, 7);
daikon_replace!(DAISY, daisy, 6);
daikon_replace!(DAISY, daisy, 5);
daikon_replace!(DAISY, daisy, 4);
daikon_replace!(DAISY, daisy, 3);
daikon_replace!(DAISY, daisy, 2);
daikon_replace!(DAISY, daisy, 1);

pub fn init() {
    skyline::install_hooks!(
        dtm_handle_peachdaikon_8_prob,
        dtm_handle_peachdaikon_7_prob,
        dtm_handle_peachdaikon_6_prob,
        dtm_handle_peachdaikon_5_prob,
        dtm_handle_peachdaikon_4_prob,
        dtm_handle_peachdaikon_3_prob,
        dtm_handle_peachdaikon_2_prob,
        dtm_handle_peachdaikon_1_prob,
        dtm_handle_daisydaikon_8_prob,
        dtm_handle_daisydaikon_7_prob,
        dtm_handle_daisydaikon_6_prob,
        dtm_handle_daisydaikon_5_prob,
        dtm_handle_daisydaikon_4_prob,
        dtm_handle_daisydaikon_3_prob,
        dtm_handle_daisydaikon_2_prob,
        dtm_handle_daisydaikon_1_prob,
    );
}
