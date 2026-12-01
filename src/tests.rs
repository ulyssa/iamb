use std::iter::FromIterator as _;

use lazy_static::lazy_static;
use matrix_sdk::ruma::events::room::member::MembershipState;
use matrix_sdk::ruma::events::room::message::RoomMessageEventContent;
use matrix_sdk::ruma::events::room::power_levels::UserPowerLevel;
use matrix_sdk::ruma::{UInt, event_id, server_name, user_id};
use matrix_sdk::ruma::{assign, owned_room_alias_id};
use serde_json::{Map, Value};
use tokio::sync::mpsc::unbounded_channel;

use crate::base::EventLocation;
use crate::config::*;
use crate::prelude::*;

lazy_static! {
    pub static ref TEST_ROOM1_ALIAS: OwnedRoomAliasId = owned_room_alias_id!("#room1:example.com");
    pub static ref TEST_ROOM1_ID: OwnedRoomId =
        RoomId::new_v1(server_name!("example.com")).to_owned();
    pub static ref TEST_USER1: OwnedUserId = user_id!("@user1:example.com").to_owned();
    pub static ref TEST_USER2: OwnedUserId = user_id!("@user2:example.com").to_owned();
    pub static ref TEST_USER3: OwnedUserId = user_id!("@user3:example.com").to_owned();
    pub static ref TEST_USER4: OwnedUserId = user_id!("@user4:example.com").to_owned();
    pub static ref TEST_USER5: OwnedUserId = user_id!("@user5:example.com").to_owned();
    pub static ref MSG1_EVID: OwnedEventId = EventId::new_v1(server_name!("example.com"));
    pub static ref MSG2_EVID: OwnedEventId = EventId::new_v1(server_name!("example.com"));
    pub static ref MSG3_EVID: OwnedEventId =
        event_id!("$5jRz3KfVhaUzXtVj7k:example.com").to_owned();
    pub static ref MSG4_EVID: OwnedEventId =
        event_id!("$JP6qFV7WyXk5ZnexM3:example.com").to_owned();
    pub static ref MSG5_EVID: OwnedEventId = EventId::new_v1(server_name!("example.com"));
    pub static ref MSG1_KEY: MessageKey = MessageKey {
        // 2000-01-01T00:00:00
        ts: MessageTimeStamp(MilliSecondsSinceUnixEpoch(UInt::new(946681200).unwrap())),
        id: MSG1_EVID.clone().into()
    };
    pub static ref MSG2_KEY: MessageKey = MessageKey {
        ts: MessageTimeStamp(MilliSecondsSinceUnixEpoch(UInt::new(1).unwrap())),
        id: MSG2_EVID.clone().into()
    };
    pub static ref MSG3_KEY: MessageKey = MessageKey {
        ts: MessageTimeStamp(MilliSecondsSinceUnixEpoch(UInt::new(2).unwrap())),
        id: MSG3_EVID.clone().into()
    };
    pub static ref MSG4_KEY: MessageKey = MessageKey {
        ts: MessageTimeStamp(MilliSecondsSinceUnixEpoch(UInt::new(2).unwrap())),
        id: MSG4_EVID.clone().into()
    };
    pub static ref MSG5_KEY: MessageKey = MessageKey {
        ts: MessageTimeStamp(MilliSecondsSinceUnixEpoch(UInt::new(8).unwrap())),
        id: MSG5_EVID.clone().into()
    };
}

pub fn mock_room1_message(
    content: RoomMessageEventContent,
    sender: OwnedUserId,
    key: MessageKey,
) -> Message {
    let timestamp = key.ts.0;
    let event_id = key.id.as_origin().unwrap();

    let event = serde_json::from_value(Value::Object(Map::from_iter([
        ("type".to_owned(), Value::String("m.room.message".into())),
        ("content".to_owned(), serde_json::to_value(&content).unwrap()),
        ("event_id".to_owned(), serde_json::to_value(event_id).unwrap()),
        ("sender".to_owned(), serde_json::to_value(&sender).unwrap()),
        ("origin_server_ts".to_owned(), serde_json::to_value(timestamp).unwrap()),
        ("room_id".to_owned(), serde_json::to_value(&*TEST_ROOM1_ID).unwrap()),
    ])))
    .unwrap();

    Message::new(MessageEvent::Original(event, Default::default()), sender, timestamp.into())
}

pub fn mock_message1() -> Message {
    let content = RoomMessageEventContent::text_plain("writhe");

    mock_room1_message(content, TEST_USER1.clone(), MSG1_KEY.clone())
}

pub fn mock_message2() -> Message {
    let content = RoomMessageEventContent::text_plain("helium");

    mock_room1_message(content, TEST_USER2.clone(), MSG2_KEY.clone())
}

pub fn mock_message3() -> Message {
    let content = RoomMessageEventContent::text_plain("this\nis\na\nmultiline\nmessage");

    mock_room1_message(content, TEST_USER2.clone(), MSG3_KEY.clone())
}

pub fn mock_message4() -> Message {
    let content = RoomMessageEventContent::text_plain("help");

    mock_room1_message(content, TEST_USER1.clone(), MSG4_KEY.clone())
}

pub fn mock_message5() -> Message {
    let content = RoomMessageEventContent::text_plain("character");

    mock_room1_message(content, TEST_USER2.clone(), MSG4_KEY.clone())
}

pub fn mock_keys() -> HashMap<OwnedEventId, EventLocation> {
    let mut keys = HashMap::new();

    keys.insert(MSG1_EVID.clone(), EventLocation::Message(None, MSG1_KEY.clone()));
    keys.insert(MSG2_EVID.clone(), EventLocation::Message(None, MSG2_KEY.clone()));
    keys.insert(MSG3_EVID.clone(), EventLocation::Message(None, MSG3_KEY.clone()));
    keys.insert(MSG4_EVID.clone(), EventLocation::Message(None, MSG4_KEY.clone()));
    keys.insert(MSG5_EVID.clone(), EventLocation::Message(None, MSG5_KEY.clone()));

    keys
}

pub fn mock_messages() -> Messages {
    let mut messages = Messages::main();

    messages.insert(MSG1_KEY.clone(), mock_message1());
    messages.insert(MSG2_KEY.clone(), mock_message2());
    messages.insert(MSG3_KEY.clone(), mock_message3());
    messages.insert(MSG4_KEY.clone(), mock_message4());
    messages.insert(MSG5_KEY.clone(), mock_message5());

    messages
}

pub fn mock_room() -> RoomInfo {
    let mut room = RoomInfo::default();
    room.name = Some("Watercooler Discussion".into());
    room.keys = mock_keys();
    *room.get_thread_mut(None) = mock_messages();

    let user_id = TEST_USER2.clone();
    let name = "User 2";
    room.display_names.set(user_id.clone(), Some(name.to_string()), true);

    let member = MemberSummary {
        user_id: user_id.clone(),
        display_name: Some(name.to_string()),
        power_level: UserPowerLevel::Int(50.into()),
        membership: MembershipState::Join,
    };
    room.memberships.insert(user_id, member);

    room
}

pub fn mock_dirs() -> DirectoryValues {
    DirectoryValues {
        cache: PathBuf::new(),
        data: PathBuf::new(),
        logs: PathBuf::new(),
        downloads: None,
    }
}

pub fn mock_tunables() -> TunableValues {
    TunableValues {
        default_markup: Default::default(),
        ignorecase: false,
        default_register: None,
        default_room: None,
        default_via: Default::default(),
        encryption: Encryption::default().values(),
        input_prompt: None,
        log_level: "warn".into(),
        max_log_files: 7,
        message_formatted_display: true,
        message_shortcode_display: false,
        normal_after_send: true,
        proxy: Proxy::default().values(),
        reaction_display: true,
        reaction_shortcode_display: false,
        read_receipt_send: true,
        read_receipt_trigger: Default::default(),
        read_receipt_display: true,
        room_labels: Default::default(),
        request_timeout: 120,
        sort: SortOverrides::default().values(),
        state_event_display: true,
        sync_delay_ms: 1000,
        terminal: Terminal::default().values(),
        theme: "default".into(),
        typing_notice_send: true,
        typing_notice_display: true,
        rooms: Default::default(),
        users: vec![(TEST_USER5.clone(), UserDisplayTunables {
            color: Some(Color::Black),
            name: Some("USER 5".into()),
        })]
        .into_iter()
        .collect::<HashMap<_, _>>(),
        open_command: None,
        external_edit_file_suffix: String::from(".md"),
        username_display: UserDisplayStyle::Username,
        message_user_color: false,
        mouse: Default::default(),
        notifications: Notifications {
            enabled: false,
            via: NotifyVia::default(),
            show_message: true,
            sound_hint: None,
            reactions: false,
            reactions_other_users: false,
            reactions_calmed_rooms: false,
            reaction_context: 50,
        },
        image_preview: assign!(ImagePreview::default().values(), {enabled: false}),
        user_gutter_width: 30,
        tabstop: 4,
        // Most rendering tests check the exact output, so leave highlighting off unless a test
        // turns it on.
        code_highlight: false,
        code_highlight_theme: "Monokai Extended".into(),
        members_split: Default::default(),
        default_split: Default::default(),
        ssl_verify: true,
        cache_policy: Default::default(),
        send_on_enter: true,
        date_format: "%A, %B %d %Y".to_string(),
        time_format: "  [%T]".to_string(),
        time_gutter_width: 12,
        reply_on_insert: false,
    }
}

pub fn mock_settings() -> ApplicationSettings {
    ApplicationSettings {
        layout_json: PathBuf::new(),
        session_json: PathBuf::new(),
        device_json: PathBuf::new(),
        session_json_old: PathBuf::new(),
        sled_dir: PathBuf::new(),
        sqlite_dir: PathBuf::new(),
        sqlite_cache_dir: PathBuf::new(),

        profile_name: "test".into(),
        user_id: user_id!("@user:example.com").to_owned(),
        profile: ProfileConfig {
            user_id: Some(user_id!("@user:example.com").to_owned()),
            password_file: None,
            url: None,
            settings: None,
            dirs: None,
            layout: None,
            macros: None,
            aliases: None,
            theme: None,
        },
        tunables: mock_tunables(),
        dirs: mock_dirs(),
        layout: Default::default(),
        macros: HashMap::default(),
        aliases: Aliases::default(),
        theme: crate::config::theme::default_theme().values().into(),
        themes: Default::default(),
        enable_enhanced_keys: false,
    }
}

pub async fn mock_store() -> ProgramStore {
    let (tx, _) = unbounded_channel();
    let (receipts, _) = unbounded_channel();
    let client = matrix_sdk::Client::builder()
        .homeserver_url("https://localhost")
        // don't panic if no certs are available like in a nix build sandbox
        .disable_ssl_verification()
        .build()
        .await
        .unwrap();
    let worker = Requester { tx, receipts, client };

    let mut store = ChatStore::new(worker, mock_settings()).unwrap();

    // Add presence information.
    store.presences.get_or_default(TEST_USER1.clone());
    store.presences.get_or_default(TEST_USER2.clone());
    store.presences.get_or_default(TEST_USER3.clone());
    store.presences.get_or_default(TEST_USER4.clone());
    store.presences.get_or_default(TEST_USER5.clone());

    let room_id = TEST_ROOM1_ID.clone();
    let info = mock_room();

    store.rooms.insert(room_id.clone(), info);
    store.aliases.insert(TEST_ROOM1_ALIAS.clone(), room_id);

    ProgramStore::new(store)
}
