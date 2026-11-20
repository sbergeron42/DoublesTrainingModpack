mod containers;
pub use containers::*;
mod structures;
pub use structures::*;

pub const NX_SUBMENU_ROWS: usize = 8;
pub const NX_SUBMENU_COLUMNS: usize = 4;

/// A non-opening placeholder until the plugin supplies a fighter's named hits.
pub fn runtime_placeholder_tab<'a>(id: &'a str, title: &'a str) -> Tab<'a> {
    Tab {
        id, title,
        submenus: StatefulTable::with_items(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS, vec![SubMenu {
            id: "hit_no_partner",
            title: "Start a match with a partner first",
            help_text: "Choose a partner CPU in the Partner tab, in a match.",
            submenu_type: SubMenuType::ToggleMultiple,
            toggles: StatefulTable::new(NX_SUBMENU_ROWS, NX_SUBMENU_COLUMNS),
            slider: None,
        }]),
    }
}
