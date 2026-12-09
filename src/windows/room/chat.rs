//! Window for Matrix rooms
use std::convert::TryInto;
use std::ffi::{OsStr, OsString};
use std::fs;
use std::process::Command;

use edit::Builder;
use edit::edit_with_builder as external_edit;
use matrix_sdk::RoomState as MatrixRoomState;
use matrix_sdk::attachment::AttachmentConfig;
use matrix_sdk::attachment::{AttachmentInfo, BaseImageInfo};
use matrix_sdk::media::{MediaFormat, MediaRequestParameters};
use matrix_sdk::room::reply::{EnforceThread, Reply};
use matrix_sdk::ruma::events::Mentions;
use matrix_sdk::ruma::events::StateEventType;
use matrix_sdk::ruma::events::reaction::ReactionEventContent;
use matrix_sdk::ruma::events::relation::Annotation;
use matrix_sdk::ruma::events::room::message::{
    AddMentions,
    ForwardThread,
    MessageFormat,
    ReplyWithinThread,
    TextMessageEventContent,
};
use matrix_sdk::ruma::events::room::pinned_events::RoomPinnedEventsEventContent;
use matrix_sdk::send_queue::RoomSendQueueError;
use modalkit::editing::context::EditContext;
use modalkit::editing::history::{self, HistoryList};
use modalkit::editing::store::RegisterError;
use modalkit::keybindings::dialog::{Dialog, MultiChoice, MultiChoiceItem};
use modalkit_ratatui::PromptActions;
use modalkit_ratatui::textbox::{TextBox, TextBoxState};
use ratatui::prelude::Stylize;
use regex::Regex;

use crate::base::{CopyTarget, DownloadFlags, EchoLocation};
use crate::config::EncryptionIndicatorLocation;
use crate::message::{MessageId, text_to_message, text_to_text_message_event_content};
use crate::prelude::*;
use crate::util::SuspendedTty;
use crate::windows::room::scrollback::{Scrollback, ScrollbackState};

/// How long to wait for a message to load before giving up on jumping to it.
///
/// History loads one page roughly every two seconds, for up to `MESSAGE_NEED_TTL` pages.
const PENDING_JUMP_TIMEOUT: Duration = Duration::from_secs(120);

/// State needed for rendering [Chat].
pub struct ChatState {
    room_id: OwnedRoomId,
    room: MatrixRoom,

    tbox: TextBoxState<IambInfo>,
    sent: HistoryList<EditRope>,
    sent_scrollback: history::ScrollbackState,

    scrollback: ScrollbackState,
    focus: RoomFocus,

    reply_to: Option<MessageKey>,
    editing: Option<MessageKey>,

    /// A message to jump to once it has been loaded, and when the jump was requested.
    pending_jump: Option<(OwnedEventId, Instant)>,
}

impl ChatState {
    pub fn new(room: MatrixRoom, thread: Option<OwnedEventId>, store: &mut ProgramStore) -> Self {
        let room_id = room.room_id().to_owned();
        let scrollback = ScrollbackState::new(room_id.clone(), thread.clone());
        let id = IambBufferId::Room(room_id.clone(), thread.into(), RoomFocus::MessageBar);
        let ebuf = store.load_buffer(id);
        let tbox = TextBoxState::new(ebuf);

        ChatState {
            room_id,
            room,

            tbox,
            sent: HistoryList::new(EditRope::from(""), 100),
            sent_scrollback: history::ScrollbackState::Pending,

            scrollback,
            focus: RoomFocus::MessageBar,

            reply_to: None,
            editing: None,
            pending_jump: None,
        }
    }

    pub fn thread(&self) -> Option<&OwnedEventId> {
        self.scrollback.thread()
    }

    fn get_reply_to<'a>(&self, info: &'a RoomInfo) -> Option<&'a OriginalRoomMessageEvent> {
        let thread = self.scrollback.get_thread(info)?;
        let key = self.reply_to.as_ref()?;
        let msg = thread.get(key)?;

        if let MessageEvent::Original(ev, _) = &msg.event {
            Some(ev)
        } else {
            None
        }
    }

    fn reset(&mut self) -> EditRope {
        self.reply_to = None;
        self.editing = None;
        self.tbox.reset()
    }

    pub fn refresh_room(&mut self, store: &mut ProgramStore) {
        if let Some(room) = store.application.worker.client.get_room(self.id()) {
            self.room = room;
        }
    }

    /// Where to put the cursor for a loaded message.
    ///
    /// A thread reply can't be shown in the main timeline, so that lands on its thread root.
    fn jump_target(&self, info: &RoomInfo, event_id: &EventId) -> Option<MessageKey> {
        let (thread, key) = info.get_message_location(event_id)?;

        match thread {
            Some(root) if self.thread().is_none() => info.get_message_key(root).cloned(),
            _ => Some(key.clone()),
        }
    }

    fn jump_to_message(
        &mut self,
        event_id: OwnedEventId,
        store: &mut ProgramStore,
    ) -> IambResult<EditInfo> {
        let info = store.application.rooms.get_or_default(self.room_id.clone());

        if let Some(key) = self.jump_target(info, &event_id) {
            self.pending_jump = None;
            self.scrollback.goto_message(key);
            self.focus = RoomFocus::Scrollback;

            return Ok(None);
        }

        store
            .application
            .need_load
            .need_message(self.room_id.clone(), event_id.clone());
        self.pending_jump = Some((event_id, Instant::now()));

        let msg = "Loading message; will jump to it once it arrives";
        Ok(Some(InfoMessage::from(msg)))
    }

    /// Finish a jump that was waiting on its message to load.
    fn complete_pending_jump(&mut self, store: &mut ProgramStore) {
        let Some((event_id, requested)) = &self.pending_jump else {
            return;
        };

        let info = store.application.rooms.get_or_default(self.room_id.clone());

        if let Some(key) = self.jump_target(info, event_id) {
            self.pending_jump = None;
            self.scrollback.goto_message(key);
            self.focus = RoomFocus::Scrollback;
        } else if info.reached_timeline_start || requested.elapsed() >= PENDING_JUMP_TIMEOUT {
            // The whole history is loaded without it, or it's too far back to find.
            self.pending_jump = None;

            let msg = "Unable to jump to message: it's too far back in the room's history";
            store.application.draw_error = Some(msg.into());
        }
    }

    pub async fn timeline_command(
        &mut self,
        act: TimelineAction,
        _: ProgramContext,
        store: &mut ProgramStore,
    ) -> IambResult<EditInfo> {
        match act {
            TimelineAction::GotoEvent(event_id) => self.jump_to_message(event_id, store),
        }
    }

    pub async fn message_command(
        &mut self,
        act: MessageAction,
        ctx: ProgramContext,
        store: &mut ProgramStore,
    ) -> IambResult<Vec<(Action<IambInfo>, EditContext)>> {
        let client = &store.application.worker.client;

        let settings = &store.application.settings;
        let info = store.application.rooms.get_or_default(self.room_id.clone());

        let msg = self.scrollback.get(info).ok_or(IambError::NoSelectedMessage)?;

        match act {
            MessageAction::Cancel(skip_confirm) => {
                if skip_confirm {
                    self.reset();

                    return Ok(vec![]);
                }

                self.reply_to = None;
                self.editing = None;

                let msg = "Would you like to clear the message bar?";
                let act = PromptAction::Abort(false);
                let prompt = PromptYesNo::new(msg, vec![Action::from(act)]);
                let prompt = Box::new(prompt);

                Err(UIError::NeedConfirm(prompt))
            },
            MessageAction::Copy(target) => {
                #[cfg(feature = "desktop")]
                let clipboard = &mut store.application.clipboard;
                #[cfg(not(feature = "desktop"))]
                let clipboard = &mut ();

                msg_copy(ctx, client, msg, settings, target, clipboard).await
            },
            MessageAction::Download(filename, flags) => {
                msg_download(
                    ctx,
                    client,
                    msg,
                    &store.application.settings,
                    filename,
                    flags,
                    &store.application.settings.tunables,
                )
                .await
            },
            MessageAction::Edit => {
                if msg.sender != settings.user_id {
                    let msg = "Cannot edit messages sent by someone else";
                    let err = UIError::Failure(msg.into());

                    return Err(err);
                }

                let Some(msgtype) = msg.event.msgtype() else {
                    let msg = "Cannot edit this type of message";
                    let err = UIError::Failure(msg.into());

                    return Err(err);
                };

                let text = match msgtype {
                    MessageType::Text(msg) => msg.body.as_str(),
                    _ => {
                        let msg = "Cannot edit a non-text message";
                        let err = UIError::Failure(msg.into());

                        return Err(err);
                    },
                };

                self.tbox.set_text(text);
                self.reply_to = msg.reply_to().and_then(|id| info.get_message_key(&id)).cloned();
                self.editing = self.scrollback.get_key(info);
                self.focus = RoomFocus::MessageBar;

                Ok(vec![])
            },
            MessageAction::React(reaction, literal) => {
                let msg = self.scrollback.get(info).unwrap();
                msg_react(
                    msg,
                    settings,
                    info,
                    &store.application.worker,
                    self.id(),
                    reaction,
                    literal,
                )
                .await
            },
            MessageAction::Pin | MessageAction::Unpin => {
                let pin = act == MessageAction::Pin;

                msg_pin(pin, msg, self.id(), &store.application.worker, settings).await
            },
            MessageAction::Redact(reason, skip_confirm) => {
                msg_redact(msg, &store.application.worker, self.id(), reason, skip_confirm).await
            },
            MessageAction::Reply => {
                self.reply_to = self.scrollback.get_key(info);
                self.focus = RoomFocus::MessageBar;

                Ok(vec![])
            },
            MessageAction::Replied => {
                let Some(reply) = msg.reply_to() else {
                    let msg = "Selected message is not a reply";
                    return Err(UIError::Failure(msg.into()));
                };

                let msg = self.jump_to_message(reply, store)?;
                let msg = msg.map(|msg| (Action::ShowInfoMessage(msg), ctx));

                Ok(msg.into_iter().collect())
            },
            MessageAction::Unreact(reaction, literal) => {
                let msg = self.scrollback.get(info).unwrap();
                msg_unreact(
                    msg,
                    settings,
                    info,
                    &store.application.worker,
                    self.id(),
                    reaction,
                    literal,
                )
                .await
            },
        }
    }

    /// Generate a [`Reply`] setting thread info and reply_to (if `set_reply` is true)
    fn generate_reply_info(&self, info: &RoomInfo, set_reply: bool) -> Option<Reply> {
        let thread_last = self.scrollback.thread().and_then(|id| info.get_thread_last(id));

        let (event_id, enforce_thread) = if let Some(last) = thread_last {
            if let Some(m) = self.get_reply_to(info) &&
                set_reply
            {
                // thread reply
                (m.event_id.to_owned(), EnforceThread::Threaded(ReplyWithinThread::Yes))
            } else {
                // thread message
                (last.event_id.to_owned(), EnforceThread::Threaded(ReplyWithinThread::No))
            }
        } else if let Some(m) = self.get_reply_to(info) &&
            set_reply
        {
            // normal reply in main timeline:
            (m.event_id.to_owned(), EnforceThread::Unthreaded)
        } else {
            // not any kind of reply:
            return None;
        };

        Some(Reply {
            add_mentions: AddMentions::No,
            event_id,
            enforce_thread,
        })
    }

    /// Generate an attachment for this room based on the current message bar state.
    fn generate_attachment_config(
        &self,
        info: &RoomInfo,
        add_caption: bool,
        settings: &ApplicationSettings,
    ) -> AttachmentConfig {
        let mut config = AttachmentConfig::new();
        config.caption = add_caption
            .then(|| self.tbox.get())
            .filter(|c| !c.is_blank())
            .map(|c| c.trim_end().to_string())
            .and_then(|c| text_to_text_message_event_content(c, settings.tunables.default_markup));

        let mentions = if let Some(content) = &config.caption {
            extract_mentions(content)
        } else {
            Mentions::new()
        };
        config.mentions = Some(mentions);

        config.reply = self.generate_reply_info(info, add_caption);
        config
    }

    pub async fn send_command(
        &mut self,
        act: SendAction,
        _: ProgramContext,
        store: &mut ProgramStore,
    ) -> IambResult<EditInfo> {
        let settings = &store.application.settings;
        let tunables = &settings.tunables;
        let room = get_joined(self.id(), &store.application.worker)?;
        let info = store.application.rooms.get_or_default(self.id().to_owned());

        match act {
            SendAction::Submit | SendAction::SubmitFromEditor => {
                let msg = self.tbox.get();

                let msg = if let SendAction::SubmitFromEditor = act {
                    let suffix =
                        store.application.settings.tunables.external_edit_file_suffix.as_str();
                    // Give the terminal back to the editor, and take it again
                    // however we leave this block.
                    let _tty = SuspendedTty::new(&store.application.settings);
                    let edited_msg =
                        external_edit(msg.trim_end().to_string(), Builder::new().suffix(suffix))?
                            .trim_end()
                            .to_string();
                    if edited_msg.is_empty() {
                        self.tbox.reset();
                        return Ok(None);
                    }
                    edited_msg
                } else if msg.is_blank() {
                    return Ok(None);
                } else {
                    msg.trim_end().to_string()
                };

                let mut msg = text_to_message(msg.into(), tunables.default_markup);

                let mentions = if let MessageType::Text(content) = &msg.msgtype {
                    extract_mentions(content)
                } else {
                    Mentions::new()
                };
                msg = msg.add_mentions(mentions);

                if let Some(key) = &self.editing {
                    let id = match &key.id {
                        MessageId::Origin(id) => id,
                        MessageId::Local(transaction_id) => {
                            match info.echo_keys.get(transaction_id) {
                                Some(EchoLocation::Replaced(id)) => id,
                                Some(EchoLocation::Message(thread, orig_key)) => {
                                    let Some(MessageEvent::Local(_, handle, _)) = info
                                        .get_thread(thread.as_deref())
                                        .and_then(|thread| thread.get(orig_key))
                                        .map(|msg| &msg.event)
                                    else {
                                        let msg = "local echo not found in store";
                                        return Err(UIError::Failure(msg.into()));
                                    };

                                    let succeeded = handle
                                        .edit(msg.into())
                                        .await
                                        .map_err(RoomSendQueueError::from)
                                        .map_err(IambError::from)?;

                                    if !succeeded {
                                        let msg = "local echo was already sent; please retry";
                                        return Err(UIError::Failure(msg.into()));
                                    }

                                    self.reset();
                                    return Ok(None);
                                },
                                None => {
                                    let msg = "local echo not found in store";
                                    return Err(UIError::Failure(msg.into()));
                                },
                            }
                        },
                    };

                    let Some(edited_msg) = info.get_event(id) else {
                        let msg = "edited message not found in store";
                        return Err(UIError::Failure(msg.into()));
                    };

                    let MessageEvent::Original(edited_msg, _) = &edited_msg.event else {
                        let msg = "you can only edit normal messages";
                        return Err(UIError::Failure(msg.into()));
                    };

                    msg = msg.make_replacement(edited_msg.as_ref());
                } else if let Some(thread_root) = self.scrollback.thread() {
                    if let Some(m) = self.get_reply_to(info) {
                        msg = msg.make_for_thread(m, ReplyWithinThread::Yes, AddMentions::Yes);
                    } else if let Some(m) = info.get_thread_last(thread_root) {
                        msg = msg.make_for_thread(m, ReplyWithinThread::No, AddMentions::Yes);
                    } else {
                        // Internal state is wonky?
                    }
                } else if let Some(m) = self.get_reply_to(info) {
                    msg = msg.make_reply_to(m, ForwardThread::Yes, AddMentions::Yes);
                }

                room.send_queue().send(msg.into()).await.map_err(IambError::from)?;

                // Reset message bar state now that it's been sent.
                self.reset();
            },
            SendAction::Upload(file, add_caption) => {
                let caption = self.tbox.get();

                if add_caption.is_none() &&
                    (!caption.is_blank() || self.get_reply_to(info).is_some())
                {
                    let msg = "Would you like to use the message bar as a caption?";

                    let yes_act = SendAction::Upload(file.clone(), Some(true));
                    let no_act = SendAction::Upload(file, Some(false));

                    let yes_choice =
                        MultiChoiceItem::new('y', msg, vec![IambAction::from(yes_act).into()]);
                    let no_choice =
                        MultiChoiceItem::new('n', "", vec![IambAction::from(no_act).into()]);

                    let prompt = MultiChoice::new(vec![yes_choice, no_choice]);
                    let prompt = Box::new(prompt);

                    return Err(UIError::NeedConfirm(prompt));
                }

                let mime = mime_guess::from_path(&file).first_or(mime::APPLICATION_OCTET_STREAM);

                let bytes = fs::read(&file)?;
                let name = file
                    .file_name()
                    .map(OsStr::to_string_lossy)
                    .unwrap_or_else(|| Cow::from("Attachment"));

                let add_caption = add_caption.unwrap_or(false);
                let config = self.generate_attachment_config(info, add_caption, settings);

                room.send_queue()
                    .send_attachment(name.as_ref(), mime, bytes, config)
                    .await
                    .map_err(IambError::from)?;

                if add_caption {
                    self.reset();
                }
            },
            SendAction::UploadImage(width, height, bytes, add_caption) => {
                // Convert to png because arboard does not give us the mime type.
                let bytes =
                    image::ImageBuffer::from_raw(width as _, height as _, bytes.into_owned())
                        .ok_or(IambError::Clipboard)
                        .and_then(|imagebuf| {
                            let dynimage = image::DynamicImage::ImageRgba8(imagebuf);
                            let bytes = Vec::<u8>::new();
                            let mut buff = std::io::Cursor::new(bytes);
                            dynimage.write_to(&mut buff, image::ImageFormat::Png)?;
                            Ok(buff.into_inner())
                        })?;
                let mime = mime::IMAGE_PNG;
                let name = "Clipboard.png";

                let mut config = self.generate_attachment_config(info, add_caption, settings);
                config.info = Some(AttachmentInfo::Image(BaseImageInfo {
                    height: height.try_into().ok(),
                    width: width.try_into().ok(),
                    ..Default::default()
                }));

                room.send_queue()
                    .send_attachment(name, mime, bytes, config)
                    .await
                    .map_err(IambError::from)?;

                if add_caption {
                    self.reset();
                }
            },
        }

        // Jump to the end of the scrollback to show the message.
        self.scrollback.goto_latest();

        if tunables.read_receipt_trigger.on_message() &&
            let Some(thread) = self.scrollback.get_thread(info)
        {
            info.fully_read(
                self.room_id.clone(),
                thread.1.clone(),
                &store.application.worker,
                settings,
                &mut store.application.open_notifications,
            );
        }

        Ok(None)
    }

    pub fn focus_toggle(&mut self) {
        self.focus.toggle();
    }

    pub fn room(&self) -> &MatrixRoom {
        &self.room
    }

    pub fn id(&self) -> &RoomId {
        &self.room_id
    }

    pub fn current_message(&self, store: &mut ProgramStore) -> Option<MessageId> {
        let info = store.application.rooms.get_or_default(self.room_id.clone());
        self.scrollback.get_key(info).map(|key| key.id)
    }

    pub fn auto_toggle_focus(
        &mut self,
        act: &EditorAction,
        ctx: &ProgramContext,
        info: &RoomInfo,
        settings: &ApplicationSettings,
    ) -> Option<EditorAction> {
        auto_toggle_focus(
            &mut self.focus,
            act,
            ctx,
            &self.scrollback,
            &mut self.tbox,
            &mut self.reply_to,
            info,
            settings,
        )
    }

    pub fn typing_notice(
        &self,
        act: &EditorAction,
        ctx: &ProgramContext,
        store: &mut ProgramStore,
    ) {
        if !self.focus.is_msgbar() || act.is_readonly(ctx) {
            return;
        }

        if !store.application.settings.tunables.typing_notice_send {
            return;
        }

        store.application.worker.typing_notice(self.room_id.clone());
    }
}

fn get_joined(id: &RoomId, worker: &Requester) -> Result<MatrixRoom, IambError> {
    let Some(room) = worker.client.get_room(id) else {
        return Err(IambError::NotJoined);
    };

    if room.state() == MatrixRoomState::Joined {
        Ok(room)
    } else {
        Err(IambError::NotJoined)
    }
}

fn open_links(msg: &Message) -> UIError<IambInfo> {
    let links = msg.find_links();

    if links.is_empty() {
        return IambError::NoAttachment.into();
    }

    let choices = links
        .into_iter()
        .map(|l| {
            let url = l.1.to_string();
            let act = IambAction::OpenLink(url.clone()).into();
            MultiChoiceItem::new(l.0, url, vec![act])
        })
        .collect();
    let dialog = MultiChoice::new(choices);
    UIError::NeedConfirm(Box::new(dialog))
}

/// Size asked of the homeserver for an image sent without a thumbnail, the largest of the
/// sizes the Matrix spec suggests servers pre-generate.
#[cfg(feature = "desktop")]
const SERVER_THUMBNAIL: (u32, u32) = (800, 600);

/// Pick the image that `:copy image` or `:copy thumbnail` fetches.
///
/// A thumbnail is the one the sender attached; failing that, an unencrypted image is
/// thumbnailed by the homeserver, since bridges often attach none. It never falls back to
/// the full image.
#[cfg(feature = "desktop")]
fn image_request(
    thumbnail: bool,
    msgtype: Option<&MessageType>,
) -> Result<MediaRequestParameters, &'static str> {
    let file = |source| MediaRequestParameters { source, format: MediaFormat::File };

    let sender_thumbnail = match (thumbnail, msgtype) {
        (false, Some(MessageType::Image(c))) => return Ok(file(c.source.clone())),
        (false, _) => return Err("The selected message does not contain an image"),
        (true, Some(MessageType::Image(c))) => {
            if let Some(source) = c.info.as_ref().and_then(|i| i.thumbnail_source.clone()) {
                return Ok(file(source));
            }

            if let MediaSource::Plain(_) = c.source {
                let (width, height) = SERVER_THUMBNAIL;
                let size =
                    matrix_sdk::media::MediaThumbnailSettings::new(width.into(), height.into());
                let format = MediaFormat::Thumbnail(size);
                return Ok(MediaRequestParameters { source: c.source.clone(), format });
            }

            None
        },
        (true, Some(MessageType::Video(c))) => {
            c.info.as_ref().and_then(|i| i.thumbnail_source.clone())
        },
        (true, Some(MessageType::File(c))) => {
            c.info.as_ref().and_then(|i| i.thumbnail_source.clone())
        },
        (true, _) => None,
    };

    sender_thumbnail
        .map(file)
        .ok_or("The selected message does not have a thumbnail")
}

#[cfg(feature = "desktop")]
fn clipboard_error(err: arboard::Error) -> UIError<IambInfo> {
    UIError::Failure(format!("Could not use the system clipboard: {err}"))
}

#[cfg(feature = "desktop")]
pub async fn msg_copy(
    ctx: ProgramContext,
    client: &Client,
    msg: &Message,
    settings: &ApplicationSettings,
    target: CopyTarget,
    clipboard: &mut Option<arboard::Clipboard>,
) -> IambResult<Vec<(Action<IambInfo>, EditContext)>> {
    let msgtype = msg.event.msgtype();

    let info = if target == CopyTarget::File {
        let Some((source, name)) = msgtype.and_then(attachment) else {
            return Err(IambError::NoAttachment.into());
        };
        let dir = settings.dirs.downloads.clone().ok_or(IambError::NoDownloadDir)?;
        let path = save_attachment(client, source, &name, dir, DownloadFlags::NONE).await?;

        open_clipboard(clipboard)?
            .set()
            .file_list(&[&path])
            .map_err(clipboard_error)?;
        format!("Copied {} to the clipboard", path.display())
    } else {
        let thumbnail = target == CopyTarget::Thumbnail;
        let req = image_request(thumbnail, msgtype).map_err(|e| UIError::Failure(e.into()))?;
        let bytes = client
            .media()
            .get_media_content(&req, true)
            .await
            .map_err(IambError::from)?;
        let image = tokio::task::spawn_blocking(move || image::load_from_memory(&bytes))
            .await
            .map_err(|err| UIError::Failure(err.to_string()))?
            .map_err(IambError::from)?
            .into_rgba8();
        let data = arboard::ImageData {
            width: image.width() as usize,
            height: image.height() as usize,
            bytes: image.into_raw().into(),
        };

        open_clipboard(clipboard)?.set_image(data).map_err(clipboard_error)?;
        String::from("Image copied to the clipboard")
    };

    Ok(vec![(Action::ShowInfoMessage(info.into()), ctx)])
}

#[cfg(feature = "desktop")]
fn open_clipboard(
    clipboard: &mut Option<arboard::Clipboard>,
) -> IambResult<&mut arboard::Clipboard> {
    match clipboard {
        Some(clipboard) => Ok(clipboard),
        None => Ok(clipboard.insert(arboard::Clipboard::new().map_err(clipboard_error)?)),
    }
}

/// Without the `desktop` feature iamb has no access to the system clipboard.
#[cfg(not(feature = "desktop"))]
pub async fn msg_copy(
    _: ProgramContext,
    _: &Client,
    _: &Message,
    _: &ApplicationSettings,
    _: CopyTarget,
    _: &mut (),
) -> IambResult<Vec<(Action<IambInfo>, EditContext)>> {
    let msg = "This build of iamb has no clipboard support";
    Err(UIError::Failure(msg.into()))
}

fn attachment(msgtype: &MessageType) -> Option<(MediaSource, String)> {
    match msgtype {
        MessageType::Audio(c) => Some((c.source.clone(), c.filename().to_owned())),
        MessageType::File(c) => Some((c.source.clone(), c.filename().to_owned())),
        MessageType::Image(c) => Some((c.source.clone(), c.filename().to_owned())),
        MessageType::Video(c) => Some((c.source.clone(), c.filename().to_owned())),
        _ => None,
    }
}

/// Turn a file name taken from an event into a single path component, so it cannot
/// leave the downloads directory whichever separators the platform accepts.
fn local_filename(name: &str) -> String {
    let name = name.replace(['/', '\\'], "_");

    // NTFS reads "a:b" as stream b of file a, and the other characters are not allowed.
    // debt: reserved names such as CON or a trailing dot still pass; a sanitizer crate
    // like sanitize-filename would cover them if iamb takes on the dependency.
    #[cfg(windows)]
    let name: String = name
        .chars()
        .map(|c| {
            if c.is_control() || "<>:\"|?*".contains(c) {
                '_'
            } else {
                c
            }
        })
        .collect();

    let mut parts = std::path::Path::new(&name).components();

    // Anything but one plain component, such as "..", "" or a Windows drive prefix
    // like "C:", would make PathBuf::push leave or replace the directory.
    match (parts.next(), parts.next()) {
        (Some(std::path::Component::Normal(_)), None) => name,
        _ => String::from("attachment"),
    }
}

/// Save an attachment under `filename`, or under its own name when `filename` is a
/// directory, and return the path it was written to.
async fn save_attachment(
    client: &Client,
    source: MediaSource,
    msg_filename: &str,
    mut filename: PathBuf,
    flags: DownloadFlags,
) -> IambResult<PathBuf> {
    let media = client.media();
    if filename.is_dir() {
        filename.push(local_filename(msg_filename));
    }
    if filename.exists() && !flags.contains(DownloadFlags::FORCE) {
        // Find an incrementally suffixed filename, e.g. image-2.jpg -> image-3.jpg
        if let Some(stem) = filename.file_stem().and_then(OsStr::to_str) {
            let ext = filename.extension();
            let mut filename_incr = filename.clone();
            for n in 1..=1000 {
                if let Some(ext) = ext.and_then(OsStr::to_str) {
                    filename_incr.set_file_name(format!("{stem}-{n}.{ext}"));
                } else {
                    filename_incr.set_file_name(format!("{stem}-{n}"));
                }

                if !filename_incr.exists() {
                    filename = filename_incr;
                    break;
                }
            }
        }
    }
    if !filename.exists() || flags.contains(DownloadFlags::FORCE) {
        let req = MediaRequestParameters { source, format: MediaFormat::File };

        let bytes = media.get_media_content(&req, true).await.map_err(IambError::from)?;

        fs::write(filename.as_path(), bytes.as_slice())?;
    } else if !flags.contains(DownloadFlags::OPEN) {
        let msg = format!(
            "The file {} already exists; add ! to end of command to overwrite it.",
            filename.display()
        );
        let err = UIError::Failure(msg);

        return Err(err);
    }
    Ok(filename)
}

pub async fn msg_download(
    ctx: ProgramContext,
    client: &Client,
    msg: &Message,
    settings: &ApplicationSettings,
    filename: Option<PathBuf>,
    flags: DownloadFlags,
    tunables: &TunableValues,
) -> IambResult<Vec<(Action<IambInfo>, EditContext)>> {
    if let MessageEvent::State(_) = &msg.event {
        let err = open_links(msg);
        return Err(err);
    }

    if let Some(msgtype) = msg.event.msgtype() {
        // A location message has no attachment to download, so `:open`
        // hands its `geo:` URI over to the system handler, which will
        // let the desktop open it with an application of its choosing.
        if let Some(geo_uri) = location_geo_uri(msgtype) {
            if !flags.contains(DownloadFlags::OPEN) {
                return Err(IambError::NoAttachment.into());
            }

            let target = OsString::from(geo_uri.to_owned());

            return match open_command(tunables.open_command.as_ref(), target) {
                Ok(_) => {
                    Ok(vec![(
                        Action::ShowInfoMessage(InfoMessage::from(format!("Opened {geo_uri}"))),
                        ctx,
                    )])
                },
                Err(err) => Err(err),
            };
        }

        let filename = match (filename, &settings.dirs.downloads) {
            (Some(f), _) => f,
            (None, Some(downloads)) => downloads.clone(),
            (None, None) => return Err(IambError::NoDownloadDir.into()),
        };
        let Some((source, msg_filename)) = attachment(msgtype) else {
            if !flags.contains(DownloadFlags::OPEN) {
                return Err(IambError::NoAttachment.into());
            }
            let err = open_links(msg);
            return Err(err);
        };
        let filename =
            save_attachment(client, source, &msg_filename, filename, flags.clone()).await?;
        let info = if flags.contains(DownloadFlags::OPEN) {
            let target = filename.clone().into_os_string();
            match open_command(settings.tunables.open_command.as_ref(), target) {
                Ok(_) => {
                    InfoMessage::from(format!(
                        "Attachment downloaded to {} and opened",
                        filename.display()
                    ))
                },
                Err(err) => {
                    return Err(err);
                },
            }
        } else {
            InfoMessage::from(format!("Attachment downloaded to {}", filename.display()))
        };

        return Ok(vec![(Action::ShowInfoMessage(info), ctx)]);
    }

    Err(IambError::NoAttachment.into())
}

pub async fn msg_react(
    msg: &Message,
    settings: &ApplicationSettings,
    info: &RoomInfo,
    worker: &Requester,
    id: &RoomId,
    reaction: String,
    literal: bool,
) -> IambResult<Vec<(Action<IambInfo>, EditContext)>> {
    let emoji = if literal {
        reaction
    } else if let Some(emoji) =
        emojis::get(&reaction).or_else(|| emojis::get_by_shortcode(&reaction))
    {
        emoji.to_string()
    } else {
        let msg = format!(
            "{reaction:?} is not a known Emoji shortcode; do you want to react with exactly {reaction:?}?"
        );
        let act = IambAction::Message(MessageAction::React(reaction, true));
        let prompt = PromptYesNo::new(msg, vec![Action::from(act)]);
        let prompt = Box::new(prompt);

        return Err(UIError::NeedConfirm(prompt));
    };

    let room = get_joined(id, worker)?;
    let event_id = match &msg.event {
        MessageEvent::EncryptedOriginal(ev) => ev.event_id.clone(),
        MessageEvent::EncryptedRedacted(ev) => ev.event_id.clone(),
        MessageEvent::Original(ev, _) => ev.event_id.clone(),
        MessageEvent::Local(..) => {
            // XXX: Implement reactions for local echos

            let msg = "Cannot react to a local echo";
            let err = UIError::Failure(msg.into());

            return Err(err);
        },
        MessageEvent::State(ev) => ev.event_id().to_owned(),
        MessageEvent::Sticker(ev, ..) => ev.event_id.to_owned(),
        MessageEvent::Redacted(_, _) => {
            let msg = "Cannot react to a redacted message";
            let err = UIError::Failure(msg.into());

            return Err(err);
        },
        MessageEvent::Poll(ev) => ev.event_id().to_owned(),
        MessageEvent::UnstablePoll(ev) => ev.event_id().to_owned(),
    };

    if info.user_reactions_contains(&settings.user_id, &event_id, &emoji) {
        let msg = format!("You’ve already reacted to this message with {emoji}");
        let err = UIError::Failure(msg);

        return Err(err);
    }

    let reaction = Annotation::new(event_id, emoji);
    let msg = ReactionEventContent::new(reaction);

    room.send_queue().send(msg.into()).await.map_err(IambError::from)?;

    Ok(vec![])
}

pub async fn msg_redact(
    msg: &Message,
    worker: &Requester,
    id: &RoomId,
    reason: Option<String>,
    skip_confirm: bool,
) -> IambResult<Vec<(Action<IambInfo>, EditContext)>> {
    if !skip_confirm {
        let msg = "Are you sure you want to redact this message?";
        let act = IambAction::Message(MessageAction::Redact(reason, true));
        let prompt = PromptYesNo::new(msg, vec![Action::from(act)]);
        let prompt = Box::new(prompt);

        return Err(UIError::NeedConfirm(prompt));
    }

    let room = get_joined(id, worker)?;
    let event_id = match &msg.event {
        MessageEvent::EncryptedOriginal(ev) => ev.event_id.clone(),
        MessageEvent::EncryptedRedacted(ev) => ev.event_id.clone(),
        MessageEvent::Original(ev, _) => ev.event_id.clone(),
        MessageEvent::Local(_, handle, _) => {
            let succeeded = handle
                .abort()
                .await
                .map_err(RoomSendQueueError::from)
                .map_err(IambError::from)?;

            if !succeeded {
                let msg = "local echo was already sent; please retry";
                let err = UIError::Failure(msg.into());

                return Err(err);
            }

            return Ok(vec![]);
        },
        MessageEvent::State(ev) => ev.event_id().to_owned(),
        MessageEvent::Sticker(ev, ..) => ev.event_id.to_owned(),
        MessageEvent::Redacted(_, _) => {
            let msg = "Cannot redact already redacted message";
            let err = UIError::Failure(msg.into());

            return Err(err);
        },
        MessageEvent::Poll(ev) => ev.event_id().to_owned(),
        MessageEvent::UnstablePoll(ev) => ev.event_id().to_owned(),
    };

    let event_id = event_id.as_ref();
    let reason = reason.as_deref();
    let _ = room.redact(event_id, reason, None).await.map_err(IambError::from)?;

    Ok(vec![])
}

pub async fn msg_unreact(
    msg: &Message,
    settings: &ApplicationSettings,
    info: &RoomInfo,
    worker: &Requester,
    id: &RoomId,
    reaction: Option<String>,
    literal: bool,
) -> IambResult<Vec<(Action<IambInfo>, EditContext)>> {
    let emoji = match reaction {
        reaction if literal => reaction,
        Some(reaction) => {
            if let Some(emoji) =
                emojis::get(&reaction).or_else(|| emojis::get_by_shortcode(&reaction))
            {
                Some(emoji.to_string())
            } else {
                let msg = format!(
                    "{reaction:?} is not a known Emoji shortcode; do you want to remove exactly {reaction:?}?"
                );
                let act = IambAction::Message(MessageAction::Unreact(Some(reaction), true));
                let prompt = PromptYesNo::new(msg, vec![Action::from(act)]);
                let prompt = Box::new(prompt);

                return Err(UIError::NeedConfirm(prompt));
            }
        },
        None => None,
    };

    let room = get_joined(id, worker)?;
    let event_id = match &msg.event {
        MessageEvent::EncryptedOriginal(ev) => ev.event_id.clone(),
        MessageEvent::EncryptedRedacted(ev) => ev.event_id.clone(),
        MessageEvent::Original(ev, _) => ev.event_id.clone(),
        MessageEvent::Local(..) => {
            let msg = "Cannot unreact to a local echo";
            let err = UIError::Failure(msg.into());

            return Err(err);
        },
        MessageEvent::State(ev) => ev.event_id().to_owned(),
        MessageEvent::Sticker(ev, ..) => ev.event_id.to_owned(),
        MessageEvent::Redacted(_, _) => {
            let msg = "Cannot unreact to a redacted message";
            let err = UIError::Failure(msg.into());

            return Err(err);
        },
        MessageEvent::Poll(ev) => ev.event_id().to_owned(),
        MessageEvent::UnstablePoll(ev) => ev.event_id().to_owned(),
    };

    let reactions = match info.reactions.get(&event_id) {
        Some(r) => r,
        None => return Ok(vec![]),
    };

    let reactions = reactions.iter().filter_map(|(event_id, (reaction, user_id, _))| {
        if user_id != &settings.user_id {
            return None;
        }

        if let Some(emoji) = &emoji {
            if emoji == reaction {
                return Some(event_id);
            } else {
                return None;
            }
        } else {
            return Some(event_id);
        }
    });

    for reaction in reactions {
        let _ = room.redact(reaction, None, None).await.map_err(IambError::from)?;
    }

    Ok(vec![])
}

pub async fn msg_pin(
    pin: bool,
    msg: &Message,
    id: &RoomId,
    worker: &Requester,
    settings: &ApplicationSettings,
) -> IambResult<Vec<(Action<IambInfo>, EditContext)>> {
    let event_id = match &msg.event {
        MessageEvent::Local(..) => {
            let msg = "Cannot pin a message that hasn't been sent yet";
            return Err(UIError::Failure(msg.into()));
        },
        MessageEvent::Redacted(..) | MessageEvent::EncryptedRedacted(_) if pin => {
            let msg = "Cannot pin a redacted message";
            return Err(UIError::Failure(msg.into()));
        },
        event => {
            event
                .event_id()
                .map(ToOwned::to_owned)
                .ok_or(IambError::NoSelectedMessage)?
        },
    };

    let room = get_joined(id, worker)?;

    let can_pin = room
        .power_levels()
        .await
        .map_err(matrix_sdk::Error::from)
        .map_err(IambError::from)?
        .user_can_send_state(&settings.user_id, StateEventType::RoomPinnedEvents);

    if !can_pin {
        return Err(IambError::InsufficientPermission.into());
    }

    // The state event holds the whole list, so rebuild it from the SDK's latest copy.
    let mut pinned = room.pinned_event_ids().unwrap_or_default();
    let position = pinned.iter().position(|id| *id == event_id);

    match (pin, position) {
        (true, Some(_)) => {
            let msg = "This message is already pinned";
            return Err(UIError::Failure(msg.into()));
        },
        (false, None) => {
            let msg = "This message is not pinned";
            return Err(UIError::Failure(msg.into()));
        },
        (true, None) => {
            pinned.push(event_id);
        },
        (false, Some(idx)) => {
            pinned.remove(idx);
        },
    }

    room.send_state_event(RoomPinnedEventsEventContent::new(pinned))
        .await
        .map_err(IambError::from)?;

    Ok(vec![])
}

macro_rules! delegate {
    ($s: expr, $id: ident => $e: expr) => {
        match $s.focus {
            RoomFocus::Scrollback => {
                match $s {
                    ChatState { scrollback: $id, .. } => $e,
                }
            },
            RoomFocus::MessageBar => {
                match $s {
                    ChatState { tbox: $id, .. } => $e,
                }
            },
        }
    };
}

impl WindowOps<IambInfo> for ChatState {
    fn draw(&mut self, area: Rect, buf: &mut Buffer, focused: bool, store: &mut ProgramStore) {
        Chat::new(store).focus(focused).render(area, buf, self)
    }

    fn dup(&self, store: &mut ProgramStore) -> Self {
        // XXX: I want each WindowSlot to have its own shared buffer, instead of each Room; need to
        // find a good way to pass that info here so that it can be part of the content id.
        let room_id = self.room_id.clone();
        let view = self.thread().cloned().into();
        let id = IambBufferId::Room(room_id.clone(), view, RoomFocus::MessageBar);
        let ebuf = store.load_buffer(id);
        let tbox = TextBoxState::new(ebuf);

        ChatState {
            room_id,
            room: self.room.clone(),

            tbox,
            sent: self.sent.clone(),
            sent_scrollback: history::ScrollbackState::Pending,

            scrollback: self.scrollback.dup(store),
            focus: self.focus,

            reply_to: None,
            editing: None,
            pending_jump: None,
        }
    }

    fn close(&mut self, _: CloseFlags, _: &mut ProgramStore) -> bool {
        // XXX: what's the right closing behaviour for a room?
        // Should write send a message?
        true
    }

    fn write(
        &mut self,
        _: Option<&str>,
        _: WriteFlags,
        _: &mut ProgramStore,
    ) -> IambResult<EditInfo> {
        // XXX: what's the right writing behaviour for a room?
        // Should write send a message?
        Ok(None)
    }

    fn get_completions(&self) -> Option<CompletionList> {
        delegate!(self, w => w.get_completions())
    }

    fn get_cursor_word(&self, style: &WordStyle) -> Option<String> {
        delegate!(self, w => w.get_cursor_word(style))
    }

    fn get_selected_word(&self) -> Option<String> {
        delegate!(self, w => w.get_selected_word())
    }
}

impl Editable<ProgramContext, ProgramStore, IambInfo> for ChatState {
    fn editor_command(
        &mut self,
        act: &EditorAction,
        ctx: &ProgramContext,
        store: &mut ProgramStore,
    ) -> EditResult<EditInfo, IambInfo> {
        // Check whether we should automatically switch between the message bar
        // or message scrollback, and use an adjusted action if we do so.
        let info = store.application.rooms.get_or_default(self.room_id.clone());
        let adjusted = self.auto_toggle_focus(act, ctx, info, &store.application.settings);
        let act = adjusted.as_ref().unwrap_or(act);

        // Send typing notice if needed.
        self.typing_notice(act, ctx, store);

        // And now we can finally run the editor command.
        match delegate!(self, w => w.editor_command(act, ctx, store)) {
            res @ Ok(_) => res,
            Err(EditError::WrongBuffer(IambBufferId::Room(room_id, view, focus)))
                if room_id == self.room_id &&
                    view == self.thread().into() &&
                    act.is_switchable(ctx) =>
            {
                // Switch focus.
                self.focus = focus;

                // Run command again.
                delegate!(self, w => w.editor_command(act, ctx, store))
            },
            #[cfg(feature = "desktop")]
            Err(EditError::Register(RegisterError::ClipboardImage(data))) => {
                let info = store.application.rooms.get_or_default(self.id().to_owned());
                let prompt = if self.tbox.get().is_blank() && self.get_reply_to(info).is_none() {
                    let msg = "Do you really want to upload the image from your system clipboard?";
                    let send = IambAction::Send(SendAction::UploadImage(
                        data.width,
                        data.height,
                        data.bytes,
                        false,
                    ));
                    let prompt = PromptYesNo::new(msg, vec![Action::from(send)]);
                    Box::new(prompt) as Box<dyn Dialog<_>>
                } else {
                    let msg_c = "Upload clipboard image with message bar as caption";
                    let act_c =
                        SendAction::UploadImage(data.width, data.height, data.bytes.clone(), true);
                    let choice_c =
                        MultiChoiceItem::new('c', msg_c, vec![IambAction::from(act_c).into()]);

                    let msg_y = "Upload clipboard image without caption";
                    let act_y =
                        SendAction::UploadImage(data.width, data.height, data.bytes.clone(), false);
                    let choice_y =
                        MultiChoiceItem::new('y', msg_y, vec![IambAction::from(act_y).into()]);

                    let msg_n = "Do not upload clipboard image";
                    let choice_n = MultiChoiceItem::new('n', msg_n, vec![Action::NoOp]);

                    let prompt = MultiChoice::new(vec![choice_c, choice_y, choice_n]);
                    Box::new(prompt) as Box<dyn Dialog<_>>
                };

                Err(EditError::NeedConfirm(prompt))
            },
            res @ Err(_) => res,
        }
    }
}

impl TerminalCursor for ChatState {
    fn get_term_cursor(&self) -> Option<(u16, u16)> {
        delegate!(self, w => w.get_term_cursor())
    }

    fn hide_term_cursor(&self) -> bool {
        delegate!(self, w => w.hide_term_cursor())
    }
}

impl Jumpable<ProgramContext, IambInfo> for ChatState {
    fn jump(
        &mut self,
        list: PositionList,
        dir: MoveDir1D,
        count: usize,
        ctx: &ProgramContext,
    ) -> IambResult<usize> {
        delegate!(self, w => w.jump(list, dir, count, ctx))
    }
}

impl Scrollable<ProgramContext, ProgramStore, IambInfo> for ChatState {
    fn scroll(
        &mut self,
        style: &ScrollStyle,
        ctx: &ProgramContext,
        store: &mut ProgramStore,
    ) -> EditResult<EditInfo, IambInfo> {
        // Send all scroll commands to the scrollback.
        //
        // If there's enough message text for scrolling to be necessary,
        // navigating with movement keys should be enough to do the job.
        self.scrollback.scroll(style, ctx, store)
    }
}

impl PromptActions<ProgramContext, ProgramStore, IambInfo> for ChatState {
    fn submit(
        &mut self,
        ctx: &ProgramContext,
        _: &mut ProgramStore,
    ) -> EditResult<Vec<(ProgramAction, ProgramContext)>, IambInfo> {
        let act = SendAction::Submit;

        Ok(vec![(IambAction::from(act).into(), ctx.clone())])
    }

    fn abort(
        &mut self,
        empty: bool,
        _: &ProgramContext,
        _: &mut ProgramStore,
    ) -> EditResult<Vec<(ProgramAction, ProgramContext)>, IambInfo> {
        let text = self.tbox.get();

        if empty && text.is_blank() {
            return Ok(vec![]);
        }

        let text = self.reset().trim();

        if text.is_empty() {
            let _ = self.sent.end();
        } else {
            self.sent.select(text);
        }

        return Ok(vec![]);
    }

    fn recall(
        &mut self,
        filter: &RecallFilter,
        dir: &MoveDir1D,
        count: &Count,
        ctx: &ProgramContext,
        _: &mut ProgramStore,
    ) -> EditResult<Vec<(ProgramAction, ProgramContext)>, IambInfo> {
        let count = ctx.resolve(count);
        let rope = self.tbox.get();

        let text = self.sent.recall(&rope, &mut self.sent_scrollback, filter, *dir, count);

        if let Some(text) = text {
            self.tbox.set_text(text);
        }

        Ok(vec![])
    }
}

impl Promptable<ProgramContext, ProgramStore, IambInfo> for ChatState {
    fn prompt(
        &mut self,
        act: &PromptAction,
        ctx: &ProgramContext,
        store: &mut ProgramStore,
    ) -> EditResult<Vec<(ProgramAction, ProgramContext)>, IambInfo> {
        if let RoomFocus::Scrollback = self.focus {
            return self.scrollback.prompt(act, ctx, store);
        }

        match act {
            PromptAction::Submit => self.submit(ctx, store),
            PromptAction::Abort(empty) => self.abort(*empty, ctx, store),
            PromptAction::Recall(filter, dir, count) => self.recall(filter, dir, count, ctx, store),
        }
    }
}

/// [StatefulWidget] for Matrix rooms.
pub struct Chat<'a> {
    store: &'a mut ProgramStore,
    focused: bool,
}

impl<'a> Chat<'a> {
    pub fn new(store: &'a mut ProgramStore) -> Chat<'a> {
        Chat { store, focused: false }
    }

    pub fn focus(mut self, focused: bool) -> Self {
        self.focused = focused;
        self
    }
}

impl StatefulWidget for Chat<'_> {
    type State = ChatState;

    fn render(self, area: Rect, buf: &mut Buffer, state: &mut Self::State) {
        state.complete_pending_jump(self.store);

        let settings = &self.store.application.settings;
        let theme = &settings.theme;

        // Determine whether we have a description to show for the message bar.
        let desc_spans = match (&state.editing, &state.reply_to, state.thread()) {
            (None, None, None) => {
                if state.room.is_tombstoned() {
                    Some(
                        Line::from(vec![
                            Span::from("This room has been upgraded! ").bold(),
                            Span::from("Use "),
                            Span::from(":follow").bold(),
                            Span::from(" to join everyone in the new room."),
                        ])
                        .centered(),
                    )
                } else {
                    None
                }
            },
            (None, None, Some(_)) => Some(Line::from("Replying in thread")),
            (Some(_), None, None) => Some(Line::from("Editing message")),
            (Some(_), None, Some(_)) => Some(Line::from("Editing message in thread")),
            (editing, Some(_), thread) => {
                self.store.application.rooms.get(state.id()).and_then(|room| {
                    let msg = state.get_reply_to(room)?;
                    let user = self
                        .store
                        .application
                        .settings
                        .get_user_span(msg.sender.as_ref(), room.display_names.get(&msg.sender));
                    let prefix = match (editing.is_some(), thread.is_some()) {
                        (true, false) => Span::from("Editing reply to "),
                        (true, true) => Span::from("Editing reply in thread to "),
                        (false, false) => Span::from("Replying to "),
                        (false, true) => Span::from("Replying in thread to "),
                    };
                    let spans = Line::from(vec![prefix, user]);

                    spans.into()
                })
            },
        };

        // Determine the region to show each UI element.
        let lines = state.tbox.has_lines(5).max(1) as u16;
        let drawh = area.height;
        let texth = lines.min(drawh).clamp(1, 5);
        let desch = if desc_spans.is_some() {
            drawh.saturating_sub(texth).min(1)
        } else {
            0
        };
        let scrollh = drawh.saturating_sub(texth).saturating_sub(desch);

        let scrollarea = Rect::new(area.x, area.y, area.width, scrollh);
        let descarea = Rect::new(area.x, scrollarea.y + scrollh, area.width, desch);
        let textarea = Rect::new(area.x, descarea.y + desch, area.width, texth);

        // Render the message bar and any description for it.
        if let Some(desc_spans) = desc_spans {
            Paragraph::new(desc_spans).render(descarea, buf);
        }

        let encryption_settings = &settings.tunables.encryption;
        let encryption_indicator = encryption_settings.get_indicator(
            EncryptionIndicatorLocation::PROMPT,
            state.room().encryption_state(),
            theme,
        );
        let input_prompt = settings.tunables.input_prompt.as_deref();
        let prompt = match (self.focused, encryption_indicator, input_prompt) {
            // User has both encryption indicator and custom prompt, combine them:
            (false, Some(i), Some(p)) => Line::from(crate::util::space(i.width() + p.width())),
            (true, Some(i), Some(p)) => Line::from(vec![i, Span::from(p)]),

            // User has custom prompt, use that:
            (false, None, Some(p)) => Line::from(crate::util::space(p.width())),
            (true, None, Some(p)) => Line::from(p),

            // User has encryption indicator, use that as prompt:
            (false, Some(i), None) => Line::from(crate::util::space(i.width())),
            (true, Some(i), None) => Line::from(i),

            // User has no encryption indicator, no custom prompt, so show "> ":
            (false, None, None) => Line::from(crate::util::space(2)),
            (true, None, None) => Line::from("> "),
        };

        let tbox = TextBox::new().style(theme.msgbar.default).prompt(prompt);
        state
            .tbox
            .set_ignorecase(self.store.application.settings.tunables.ignorecase);
        tbox.render(textarea, buf, &mut state.tbox);

        // Render the message scrollback.
        let scrollback_style = self.store.application.settings.theme.timeline.default;
        let scrollback_focused = state.focus.is_scrollback() && self.focused;
        let scrollback = Scrollback::new(self.store)
            .style(scrollback_style)
            .focus(scrollback_focused)
            .room_focus(self.focused);
        scrollback.render(scrollarea, buf, &mut state.scrollback);
    }
}

/// Returns the `geo:` URI that a location message refers to.
fn location_geo_uri(msgtype: &MessageType) -> Option<&str> {
    match msgtype {
        MessageType::Location(content) => Some(content.geo_uri()),
        _ => None,
    }
}

fn open_command(open_command: Option<&Vec<String>>, target: OsString) -> IambResult<()> {
    if let Some(mut cmd) = open_command.and_then(cmd) {
        cmd.arg(target);
        cmd.spawn()?;
        return Ok(());
    } else {
        // open::that may not return until the spawned program closes.
        tokio::task::spawn_blocking(move || {
            return open::that(target);
        });
        return Ok(());
    }
}

/// Extract mentions from `https://matrix.to` html links
fn extract_mentions(content: &TextMessageEventContent) -> Mentions {
    let Some(formatted) = content.formatted.as_ref() else {
        return Mentions::new();
    };
    if !matches!(formatted.format, MessageFormat::Html) {
        return Mentions::new();
    }
    extract_mentions_str(formatted.body.as_str())
}

fn extract_mentions_str(html: &str) -> Mentions {
    let re = Regex::new(r#"<a href="(https://matrix.to/#/@[^"]*:[^"]*)"[^>]*>"#).unwrap();

    let user_ids = re.captures_iter(html).filter_map(|capture| {
        let link = capture.get(1)?.as_str();
        let uri = MatrixToUri::parse(link).ok()?;

        if let MatrixId::User(user_id) = uri.id() {
            Some(user_id.to_owned())
        } else {
            None
        }
    });

    Mentions::with_user_ids(user_ids)
}

fn cmd(open_command: &Vec<String>) -> Option<Command> {
    if let [program, args @ ..] = open_command.as_slice() {
        let mut cmd = Command::new(program);
        cmd.args(args);
        return Some(cmd);
    }
    None
}

#[expect(
    clippy::too_many_arguments,
    reason = "this is only a seperate function to make testing easier"
)]
fn auto_toggle_focus(
    focus: &mut RoomFocus,
    act: &EditorAction,
    ctx: &ProgramContext,
    scrollback: &ScrollbackState,
    tbox: &mut TextBoxState<IambInfo>,
    reply_to: &mut Option<MessageKey>,
    info: &RoomInfo,
    settings: &ApplicationSettings,
) -> Option<EditorAction> {
    let is_insert = ctx.get_insert_style().is_some();

    match (focus, act) {
        (f @ RoomFocus::Scrollback, _) if is_insert => {
            // Insert mode commands should switch focus.
            if settings.tunables.reply_on_insert &&
                reply_to.is_none() &&
                !tbox.get_text().is_empty()
            {
                *reply_to = scrollback.get_key(info);
            }
            f.toggle();
            None
        },
        (f @ RoomFocus::Scrollback, EditorAction::InsertText(_)) => {
            // Pasting or otherwise inserting text should switch.
            if settings.tunables.reply_on_insert &&
                reply_to.is_none() &&
                !tbox.get_text().is_empty()
            {
                *reply_to = scrollback.get_key(info);
            }
            f.toggle();
            None
        },
        (
            f @ RoomFocus::Scrollback,
            EditorAction::Edit(
                op,
                EditTarget::Motion(mov @ MoveType::Line(MoveDir1D::Next), count),
            ),
        ) if ctx.resolve(op).is_motion() => {
            let count = ctx.resolve(count);

            if count > 0 && scrollback.is_latest() {
                // Trying to move down a line when already at the end of room history should
                // switch.
                f.toggle();

                // And decrement the count for the action.
                let count = count.saturating_sub(1).into();
                let target = EditTarget::Motion(mov.clone(), count);
                let dec = EditorAction::Edit(op.clone(), target);

                Some(dec)
            } else {
                None
            }
        },
        (
            f @ RoomFocus::MessageBar,
            EditorAction::Edit(
                op,
                EditTarget::Motion(mov @ MoveType::Line(MoveDir1D::Previous), count),
            ),
        ) if !is_insert && ctx.resolve(op).is_motion() => {
            let count = ctx.resolve(count);

            if count > 0 && tbox.get_cursor().y == 0 {
                // Trying to move up a line when already at the top of the msgbar should
                // switch as long as we're not in Insert mode.
                f.toggle();

                // And decrement the count for the action.
                let count = count.saturating_sub(1).into();
                let target = EditTarget::Motion(mov.clone(), count);
                let dec = EditorAction::Edit(op.clone(), target);

                Some(dec)
            } else {
                None
            }
        },
        (RoomFocus::Scrollback, _) | (RoomFocus::MessageBar, _) => {
            // Do not switch.
            None
        },
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    use modalkit::actions::{EditAction, InsertTextAction};

    use crate::tests::{TEST_ROOM1_ID, mock_store};

    fn mentions_in(html: &str) -> Vec<String> {
        extract_mentions_str(html).user_ids.iter().map(|u| u.to_string()).collect()
    }

    #[test]
    fn test_location_geo_uri() {
        use matrix_sdk::ruma::events::room::message::{
            LocationMessageEventContent,
            TextMessageEventContent,
        };

        let location = MessageType::Location(LocationMessageEventContent::new(
            "geo test".into(),
            "geo:51.5072,-0.1276".into(),
        ));
        assert_eq!(location_geo_uri(&location), Some("geo:51.5072,-0.1276"));

        let text = MessageType::Text(TextMessageEventContent::plain("not a location"));
        assert_eq!(location_geo_uri(&text), None);
    }

    #[cfg(feature = "desktop")]
    #[test]
    fn test_image_request() {
        use matrix_sdk::media::{
            MediaFormat,
            MediaRequestParameters,
            MediaThumbnailSettings,
            UniqueKey,
        };
        use matrix_sdk::ruma::events::room::ImageInfo;
        use matrix_sdk::ruma::events::room::message::{
            FileInfo,
            FileMessageEventContent,
            ImageMessageEventContent,
            TextMessageEventContent,
            VideoInfo,
            VideoMessageEventContent,
        };

        // The request types have no PartialEq, so compare their cache keys.
        let key = |r: Result<MediaRequestParameters, &str>| r.ok().map(|r| r.unique_key());
        let request = |source: &MediaSource, format| {
            Some(MediaRequestParameters { source: source.clone(), format }.unique_key())
        };
        let full_src = MediaSource::Plain("mxc://example.org/full".into());
        let full = request(&full_src, MediaFormat::File);
        let thumb_src = MediaSource::Plain("mxc://example.org/thumb".into());
        let thumb = request(&thumb_src, MediaFormat::File);

        let mut info = ImageInfo::default();
        info.thumbnail_source = Some(thumb_src.clone());
        let image = MessageType::Image(
            ImageMessageEventContent::plain("image".into(), "mxc://example.org/full".into())
                .info(Some(Box::new(info))),
        );
        assert_eq!(key(image_request(false, Some(&image))), full.clone());
        assert_eq!(key(image_request(true, Some(&image))), thumb.clone());

        // Without a sender thumbnail, the homeserver resizes the image instead of :copy
        // thumbnail falling back to the full image.
        let bare = MessageType::Image(ImageMessageEventContent::plain(
            "image".into(),
            "mxc://example.org/full".into(),
        ));
        assert_eq!(key(image_request(false, Some(&bare))), full);
        let (width, height) = SERVER_THUMBNAIL;
        let size = MediaThumbnailSettings::new(width.into(), height.into());
        let server_thumb = request(&full_src, MediaFormat::Thumbnail(size));
        assert_eq!(key(image_request(true, Some(&bare))), server_thumb);
        assert_ne!(server_thumb, full);

        // The homeserver cannot thumbnail ciphertext, so an encrypted image without a
        // sender thumbnail has none.
        let encrypted: ImageMessageEventContent = serde_json::from_value(serde_json::json!({
            "msgtype": "m.image",
            "body": "image",
            "file": {
                "url": "mxc://example.org/encrypted",
                "key": {
                    "kty": "oct",
                    "key_ops": ["encrypt", "decrypt"],
                    "alg": "A256CTR",
                    "k": "qcHVMSgYg-71CauWBezXI5qkaRb0LuIy-Wx5kIaHMIA",
                    "ext": true
                },
                "iv": "X85+XgHN+HEAAAAAAAAAAA",
                "hashes": {"sha256": "5qG4fFnbbVdlAW1jTpBGlUaOCNVJn9u3H4AqZmB5nRQ"},
                "v": "v2"
            }
        }))
        .unwrap();
        let encrypted = MessageType::Image(encrypted);
        assert!(image_request(false, Some(&encrypted)).is_ok());
        assert!(image_request(true, Some(&encrypted)).is_err());

        let mut info = VideoInfo::default();
        info.thumbnail_source = Some(thumb_src.clone());
        let video = MessageType::Video(
            VideoMessageEventContent::plain("video".into(), "mxc://example.org/video".into())
                .info(Some(Box::new(info))),
        );
        assert_eq!(key(image_request(true, Some(&video))), thumb.clone());
        assert!(image_request(false, Some(&video)).is_err());

        let video = MessageType::Video(VideoMessageEventContent::plain(
            "video".into(),
            "mxc://example.org/video".into(),
        ));
        assert!(image_request(true, Some(&video)).is_err());

        let mut info = FileInfo::default();
        info.thumbnail_source = Some(thumb_src.clone());
        let file = MessageType::File(
            FileMessageEventContent::plain("file".into(), "mxc://example.org/file".into())
                .info(Some(Box::new(info))),
        );
        assert_eq!(key(image_request(true, Some(&file))), thumb);

        let file = MessageType::File(FileMessageEventContent::plain(
            "file".into(),
            "mxc://example.org/file".into(),
        ));
        assert!(image_request(true, Some(&file)).is_err());

        let text = MessageType::Text(TextMessageEventContent::plain("text"));
        assert!(image_request(false, Some(&text)).is_err());
        assert!(image_request(true, Some(&text)).is_err());
        assert!(image_request(false, None).is_err());
    }

    #[test]
    fn test_local_filename() {
        assert_eq!(local_filename("photo.jpg"), "photo.jpg");
        assert_eq!(local_filename("../outside.jpg"), ".._outside.jpg");
        assert_eq!(local_filename("..\\outside.jpg"), ".._outside.jpg");
        assert_eq!(local_filename("a/b\\c"), "a_b_c");
        assert_eq!(local_filename(".."), "attachment");
        assert_eq!(local_filename("."), "attachment");
        assert_eq!(local_filename(""), "attachment");
        #[cfg(not(windows))]
        assert_eq!(local_filename("12:30.jpg"), "12:30.jpg");

        #[cfg(windows)]
        {
            assert_eq!(local_filename("12:30.jpg"), "12_30.jpg");
            assert_eq!(local_filename("C:photo.jpg"), "C_photo.jpg");
            assert_eq!(local_filename("a<b>\"c|d?e*.jpg"), "a_b__c_d_e_.jpg");
        }
    }

    #[test]
    fn test_extract_mentions_normal() {
        let res = mentions_in(r#"<a href="https://matrix.to/#/@user:example.com">user</a>"#);
        assert_eq!(res, vec!["@user:example.com"]);
    }

    #[test]
    fn test_extract_mentions_ignore_parameters() {
        let res =
            mentions_in(r#"<a href="https://matrix.to/#/@user:example.com?via=example.com">u</a>"#);
        assert_eq!(res, vec!["@user:example.com"]);
    }

    #[test]
    fn test_extract_mentions_title() {
        let twim = r#"<a href="https://matrix.to/#/@this-week-in:matrix.org" title="@this-week-in:matrix.org">TWIM</a>"#;
        let res = mentions_in(twim);
        assert_eq!(res, vec!["@this-week-in:matrix.org"]);
    }

    #[test]
    fn test_extract_mentions_multiple_dedupe() {
        let res = mentions_in(
            r#"<a href="https://matrix.to/#/@a:example.com">a</a> and
                   <a href="https://matrix.to/#/@b:example.com">b</a> and
                   <a href="https://matrix.to/#/@a:example.com">a again</a>"#,
        );
        assert_eq!(res, vec!["@a:example.com", "@b:example.com"]);
    }

    #[test]
    fn test_extract_mentions_skips_invalid_links() {
        let empty = vec![
            r#"<a href="https://matrix.to/#/@user:example.com/$eventid">e</a>"#,
            r#"<a href="https://matrix.to/#/@bob:">bob</a>"#,
            r#"<a href="https://matrix.to/#/@user:%E4%BE%8B.com">x</a>"#,
        ];

        for html in empty {
            assert!(mentions_in(html).is_empty());
        }

        // An invalid link is ignored, but a valid one is still extracted:
        assert_eq!(
            mentions_in(
                r#"<a href="https://matrix.to/#/@bob:">bob</a>
                   <a href="https://matrix.to/#/@user:example.com">user</a>"#
            ),
            vec!["@user:example.com"]
        );
    }

    #[test]
    fn test_extract_mentions_ignores_unformatted() {
        // URIs in plain text messages don't count as mentions:
        let plain = TextMessageEventContent::plain(
            r#"<a href="https://matrix.to/#/@user:example.com">user</a>"#,
        );
        assert!(extract_mentions(&plain).user_ids.is_empty());

        // Links to things other than users aren't mentions:
        let room = r#"<a href="https://matrix.to/#/#room:example.com">room</a>"#;
        assert!(mentions_in(room).is_empty());

        let nonmx = r#"<a href="https://example.com/@user:example.com">nope</a>"#;
        assert!(mentions_in(nonmx).is_empty());
    }

    macro_rules! move_line {
        ($dir: expr, $count: expr) => {
            EditorAction::Edit(
                EditAction::Motion.into(),
                EditTarget::Motion(MoveType::Line($dir), $count.into()),
            )
        };
    }

    #[tokio::test]
    async fn test_auto_focus() {
        let mut store = mock_store().await;
        let ctx = ProgramContext::default();

        let room_id = TEST_ROOM1_ID.clone();
        let scrollback = ScrollbackState::new(room_id.clone(), None);

        let id = IambBufferId::Room(room_id, RoomView::Main, RoomFocus::MessageBar);
        let ebuf = store.load_buffer(id);
        let mut tbox = TextBoxState::new(ebuf);
        let mut reply_to = None;
        let info = RoomInfo::default();
        let settings = &store.application.settings;

        // Start out focused on the scrollback.
        let mut focused = RoomFocus::Scrollback;

        // Inserting text toggles:
        let act = EditorAction::InsertText(InsertTextAction::Type(
            Char::from('a').into(),
            MoveDir1D::Next,
            1.into(),
        ));
        let res = auto_toggle_focus(
            &mut focused,
            &act,
            &ctx,
            &scrollback,
            &mut tbox,
            &mut reply_to,
            &info,
            settings,
        );
        assert_eq!(focused, RoomFocus::MessageBar);
        assert!(res.is_none());

        // Going down in message bar doesn't toggle:
        let act = move_line!(MoveDir1D::Next, 1);
        let res = auto_toggle_focus(
            &mut focused,
            &act,
            &ctx,
            &scrollback,
            &mut tbox,
            &mut reply_to,
            &info,
            settings,
        );
        assert_eq!(focused, RoomFocus::MessageBar);
        assert!(res.is_none());

        // But going up will:
        let act = move_line!(MoveDir1D::Previous, 1);
        let res = auto_toggle_focus(
            &mut focused,
            &act,
            &ctx,
            &scrollback,
            &mut tbox,
            &mut reply_to,
            &info,
            settings,
        );
        assert_eq!(focused, RoomFocus::Scrollback);
        assert_eq!(res, Some(move_line!(MoveDir1D::Previous, 0)));

        // Going up in scrollback doesn't toggle:
        let act = move_line!(MoveDir1D::Previous, 1);
        let res = auto_toggle_focus(
            &mut focused,
            &act,
            &ctx,
            &scrollback,
            &mut tbox,
            &mut reply_to,
            &info,
            settings,
        );
        assert_eq!(focused, RoomFocus::Scrollback);
        assert_eq!(res, None);

        // And then go back down:
        let act = move_line!(MoveDir1D::Next, 1);
        let res = auto_toggle_focus(
            &mut focused,
            &act,
            &ctx,
            &scrollback,
            &mut tbox,
            &mut reply_to,
            &info,
            settings,
        );
        assert_eq!(focused, RoomFocus::MessageBar);
        assert_eq!(res, Some(move_line!(MoveDir1D::Next, 0)));

        // Go up 2 will go up 1 in scrollback:
        let act = move_line!(MoveDir1D::Previous, 2);
        let res = auto_toggle_focus(
            &mut focused,
            &act,
            &ctx,
            &scrollback,
            &mut tbox,
            &mut reply_to,
            &info,
            settings,
        );
        assert_eq!(focused, RoomFocus::Scrollback);
        assert_eq!(res, Some(move_line!(MoveDir1D::Previous, 1)));

        // Go down 3 will go down 2 in messagebar:
        let act = move_line!(MoveDir1D::Next, 3);
        let res = auto_toggle_focus(
            &mut focused,
            &act,
            &ctx,
            &scrollback,
            &mut tbox,
            &mut reply_to,
            &info,
            settings,
        );
        assert_eq!(focused, RoomFocus::MessageBar);
        assert_eq!(res, Some(move_line!(MoveDir1D::Next, 2)));
    }
}
