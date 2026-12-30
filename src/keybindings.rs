//! # Default Keybindings
//!
//! The keybindings are set up here. We define some iamb-specific keybindings, but the default Vim
//! keys come from [modalkit::env::vim::keybindings].
use modalkit::actions::MacroAction;
use modalkit::env::CommonKeyClass;
use modalkit::env::vim::VimMode;
use modalkit::env::vim::keybindings::{InputStep, VimBindings};
use modalkit::keybindings::{EdgeEvent, EdgeRepeat, InputBindings};

use crate::base::{Keybindings, MATRIX_ID_WORD};
use crate::config::Keys;
use crate::prelude::*;

pub type IambStep = InputStep<IambInfo>;

fn once(key: &TerminalKey) -> (EdgeRepeat, EdgeEvent<TerminalKey, CommonKeyClass>) {
    (EdgeRepeat::Once, EdgeEvent::Key(*key))
}

/// Initialize the default keybinding state.
pub fn setup_keybindings(tunables: &TunableValues) -> Keybindings {
    let mut ism = Keybindings::empty();

    let vim = VimBindings::default()
        .default_split(tunables.default_split.into())
        .submit_on_enter(!tunables.send_on_enter)
        .cursor_open(MATRIX_ID_WORD.clone());

    vim.setup(&mut ism);

    let ctrl_w = "<C-W>".parse::<TerminalKey>().unwrap();
    let ctrl_m = "<C-M>".parse::<TerminalKey>().unwrap();
    let ctrl_z = "<C-Z>".parse::<TerminalKey>().unwrap();
    let key_k_uc = "K".parse::<TerminalKey>().unwrap();
    let key_m_lc = "m".parse::<TerminalKey>().unwrap();
    let key_z_lc = "z".parse::<TerminalKey>().unwrap();
    let shift_enter = "<S-Enter>".parse::<TerminalKey>().unwrap();

    let preview = IambStep::new()
        .actions(vec![IambAction::from(MessageAction::Preview).into()])
        .goto(VimMode::Normal);
    ism.add_mapping(VimMode::Normal, &[once(&key_k_uc)], &preview);

    let cwz = vec![once(&ctrl_w), once(&key_z_lc)];
    let cwcz = vec![once(&ctrl_w), once(&ctrl_z)];
    let zoom = IambStep::new()
        .actions(vec![WindowAction::ZoomToggle.into()])
        .goto(VimMode::Normal);

    ism.add_mapping(VimMode::Normal, &cwz, &zoom);
    ism.add_mapping(VimMode::Visual, &cwz, &zoom);
    ism.add_mapping(VimMode::Normal, &cwcz, &zoom);
    ism.add_mapping(VimMode::Visual, &cwcz, &zoom);

    let cwm = vec![once(&ctrl_w), once(&key_m_lc)];
    let cwcm = vec![once(&ctrl_w), once(&ctrl_m)];
    let stoggle = IambStep::new()
        .actions(vec![IambAction::ToggleScrollbackFocus.into()])
        .goto(VimMode::Normal);
    ism.add_mapping(VimMode::Normal, &cwm, &stoggle);
    ism.add_mapping(VimMode::Visual, &cwm, &stoggle);
    ism.add_mapping(VimMode::Normal, &cwcm, &stoggle);
    ism.add_mapping(VimMode::Visual, &cwcm, &stoggle);

    let shift_enter = vec![once(&shift_enter)];
    let newline = IambStep::new().actions(vec![
        InsertTextAction::Type(Char::Single('\n').into(), MoveDir1D::Previous, 1.into()).into(),
    ]);
    ism.add_mapping(VimMode::Insert, &cwm, &newline);
    ism.add_mapping(VimMode::Insert, &shift_enter, &newline);

    ism
}

impl InputBindings<TerminalKey, IambStep> for ApplicationSettings {
    fn setup(&self, bindings: &mut Keybindings) {
        for (modes, keys) in &self.macros {
            for (Keys(input, _), Keys(_, run)) in keys {
                let act = MacroAction::Run(run.clone(), Count::Contextual);
                let step = IambStep::new().actions(vec![act.into()]);
                let input = input.iter().map(once).collect::<Vec<_>>();

                for mode in &modes.0 {
                    bindings.add_mapping(*mode, &input, &step);
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use modalkit::keybindings::BindingMachine;

    use super::*;

    #[test]
    fn test_k_triggers_preview() {
        let settings = crate::tests::mock_settings();
        let mut bindings = setup_keybindings(&settings.tunables);
        let key = "K".parse::<TerminalKey>().unwrap();

        bindings.input_key(key);

        let (act, _) = bindings.pop().expect("K should produce an action");
        assert_eq!(act, IambAction::Message(MessageAction::Preview).into());
    }

    #[test]
    fn test_k_in_insert_mode_types_character() {
        let settings = crate::tests::mock_settings();
        let mut bindings = setup_keybindings(&settings.tunables);

        bindings.input_key("i".parse::<TerminalKey>().unwrap());
        while bindings.pop().is_some() {}

        bindings.input_key("K".parse::<TerminalKey>().unwrap());

        let (act, _) = bindings.pop().expect("K in insert mode should type a character");
        assert_ne!(act, IambAction::Message(MessageAction::Preview).into());
        assert!(matches!(
            act,
            Action::Editor(EditorAction::InsertText(InsertTextAction::Type(..)))
        ));
    }
}
