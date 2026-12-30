use matrix_sdk::Media;
use matrix_sdk::media::{MediaFormat, MediaRequestParameters, UniqueKey};
use ratatui::widgets::{Block, Borders, Clear};
use ratatui_image::picker::Picker;
use ratatui_image::protocol::StatefulProtocol;
use ratatui_image::{FilterType, Resize, StatefulImage};
use tokio::sync::Semaphore;

use crate::config::ImagePreviewValues;
use crate::prelude::*;

pub enum ImageStatus {
    Queued(Size),
    Downloading(Size),
    Loaded(Arc<SlicedProtocol>),
    Error(String),
}

pub enum PopupStatus {
    Loading,
    Loaded(StatefulProtocol),
    Error(String),
}

pub struct ImagePopup {
    id: u64,
    label: Option<String>,
    status: PopupStatus,
}

fn popup_area(area: Rect) -> Rect {
    let width = ((u32::from(area.width) * 85) / 100).max(20).min(u32::from(area.width)) as u16;
    let height = ((u32::from(area.height) * 85) / 100).max(10).min(u32::from(area.height)) as u16;
    let x = area.x + area.width.saturating_sub(width) / 2;
    let y = area.y + area.height.saturating_sub(height) / 2;

    Rect::new(x, y, width, height)
}

impl ImagePopup {
    pub fn render(
        &mut self,
        area: Rect,
        buf: &mut Buffer,
        theme: &ThemeValues,
        filter: FilterType,
    ) {
        let popup_rect = popup_area(area);
        Clear.render(popup_rect, buf);

        let title = match &self.label {
            Some(label) => format!(" {label} "),
            None => " Image preview ".to_string(),
        };
        let block = Block::default()
            .borders(Borders::ALL)
            .border_style(theme.windows.border_focused)
            .border_type(theme.windows.border_focused_line)
            .title(Line::from(title).style(theme.windows.title))
            .title_bottom(Line::from(" Press Esc to close ").centered());

        let inner = block.inner(popup_rect);
        block.render(popup_rect, buf);

        if inner.is_empty() {
            return;
        }

        match &mut self.status {
            PopupStatus::Loading => {
                let y = inner.y + inner.height / 2;
                let line_area = Rect::new(inner.x, y, inner.width, 1);
                Paragraph::new("Loading image...")
                    .alignment(Alignment::Center)
                    .render(line_area, buf);
            },
            PopupStatus::Error(err) => {
                let y = inner.y + inner.height / 2;
                let height = inner.height.saturating_sub(y - inner.y);
                let line_area = Rect::new(inner.x, y, inner.width, height);
                Paragraph::new(format!("Failed to load image: {err}"))
                    .style(theme.cmdbar.error)
                    .alignment(Alignment::Center)
                    .render(line_area, buf);
            },
            PopupStatus::Loaded(proto) => {
                let resize = Resize::Fit(Some(filter));
                let fitted = proto.size_for(resize.clone(), inner.into());
                let x = inner.x + inner.width.saturating_sub(fitted.width) / 2;
                let y = inner.y + inner.height.saturating_sub(fitted.height) / 2;
                let target = Rect::new(x, y, fitted.width, fitted.height);

                StatefulImage::new().resize(resize).render(target, buf, proto);
            },
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum PreviewKind {
    /// A custom `width, height` is given in pixels or defaults to the config
    Custom(Option<u16>, Option<u16>),

    /// Force the image to be rendered in Emoji presentation (i.e., 1x2 characters)
    ///
    /// This is used primarily for custom message reactions and for the `data-mx-emoticon`
    /// attribute on images, which is typically used when forcing stickers to appear like
    /// custom Emoji.
    ///
    /// In the future, we could potentially investigate using this as a way to also handle
    /// troublesome ZWJ combinations that confuse terminals or ratatui by not having clear
    /// widths across implementations.
    Emoji,
}

impl Default for PreviewKind {
    fn default() -> Self {
        Self::Custom(None, None)
    }
}

impl PreviewKind {
    fn image_size(self, picker: &Picker, image_preview: &ImagePreviewValues) -> Size {
        match self {
            Self::Emoji => Size { width: 2, height: 1 },
            Self::Custom(width, height) => {
                let font_size = picker.font_size();

                let width = width
                    .map(|width| width.div_ceil(font_size.width))
                    .unwrap_or(image_preview.size.width)
                    .min(image_preview.size.width);

                let height = height
                    .map(|height| height.div_ceil(font_size.height))
                    .unwrap_or(image_preview.size.height)
                    .min(image_preview.size.height);

                Size { width, height }
            },
        }
    }
}

pub struct PreviewManager {
    /// Image preview "protocol" picker.
    picker: Arc<Picker>,

    /// Permits for rendering images in background thread.
    permits: Arc<Semaphore>,

    /// Indexed by [`MediaSource::unique_key`]
    previews: HashMap<(String, PreviewKind), ImageStatus>,

    /// Currently open full-screen image popup, if any.
    popup: Option<ImagePopup>,

    /// Monotonically increasing ID to ignore stale async popup loads.
    next_popup_id: u64,
}

impl PreviewManager {
    pub fn new(settings: &ApplicationSettings) -> Self {
        let picker = picker_from_settings(settings);

        Self {
            picker: picker.into(),
            permits: Arc::new(Semaphore::new(2)),
            previews: Default::default(),
            popup: None,
            next_popup_id: 0,
        }
    }

    pub fn open_popup(&mut self, source: MediaSource, label: Option<String>, worker: &Requester) {
        let id = self.next_popup_id;
        self.next_popup_id += 1;

        self.popup = Some(ImagePopup { id, label, status: PopupStatus::Loading });
        worker.load_popup_image(id, source, Arc::clone(&self.picker), Arc::clone(&self.permits));
    }

    pub fn close_popup(&mut self) -> bool {
        self.popup.take().is_some()
    }

    pub fn has_popup(&self) -> bool {
        self.popup.is_some()
    }

    pub fn is_popup_loading(&self) -> bool {
        matches!(self.popup, Some(ImagePopup { status: PopupStatus::Loading, .. }))
    }

    pub fn popup_mut(&mut self) -> Option<&mut ImagePopup> {
        self.popup.as_mut()
    }

    fn set_popup_status(&mut self, id: u64, status: PopupStatus) {
        if let Some(popup) = &mut self.popup &&
            popup.id == id
        {
            popup.status = status;
        }
    }

    pub fn get(&self, source: &MediaSource, kind: PreviewKind) -> Option<&ImageStatus> {
        self.previews.get(&(source.unique_key(), kind))
    }

    fn insert(&mut self, key: String, kind: PreviewKind, status: ImageStatus) {
        self.previews.insert((key, kind), status);
    }

    /// Queue download and preparation of preview
    pub fn load(&mut self, source: &MediaSource, kind: PreviewKind, worker: &Requester) {
        let Some(status) = self.previews.get_mut(&(source.unique_key(), kind)) else {
            return;
        };

        if let ImageStatus::Queued(size) = status {
            let size = *size;
            *status = ImageStatus::Downloading(size);

            worker.load_image(
                source.to_owned(),
                kind,
                size.to_owned(),
                Arc::clone(&self.picker),
                Arc::clone(&self.permits),
            );
        }
    }

    pub fn register_preview(
        &mut self,
        settings: &ApplicationSettings,
        source: &MediaSource,
        kind: PreviewKind,
    ) {
        let key = (source.unique_key(), kind);
        if self.previews.contains_key(&key) {
            return;
        }

        let size = kind.image_size(&self.picker, &settings.tunables.image_preview);
        self.previews.insert(key, ImageStatus::Queued(size));
    }
}

fn picker_from_query() -> Picker {
    // XXX: documentation says to use this query on alternate screen but it seems to be fine
    Picker::from_query_stdio().unwrap_or_else(|e| {
        tracing::warn!("Failed to setup image previews (falling back to halfblock rendering): {e}");
        Picker::halfblocks()
    })
}

fn picker_from_settings(settings: &ApplicationSettings) -> Picker {
    let mut picker = if !settings.tunables.image_preview.enabled {
        // Skip any auto-detection and use halfblocks when disabled:
        Picker::halfblocks()
    } else if let Some(font_size) = settings.tunables.image_preview.protocol.font_size {
        #[expect(deprecated, reason = "from_query_stdio doesn't work on windows")]
        Picker::from_fontsize(font_size.into())
    } else {
        picker_from_query()
    };

    // user forced protocol type; use that
    if let Some(protocol_type) = settings.tunables.image_preview.protocol.r#type {
        picker.set_protocol_type(protocol_type);
    }

    picker
}

async fn fetch_image_reader(
    media: Media,
    source: MediaSource,
) -> Result<image::ImageReader<std::io::Cursor<Vec<u8>>>, IambError> {
    media
        .get_media_content(&MediaRequestParameters { source, format: MediaFormat::File }, true)
        .await
        .map(std::io::Cursor::new)
        .map(image::ImageReader::new)
        .map_err(IambError::Matrix)
        .and_then(|reader| reader.with_guessed_format().map_err(IambError::IOError))
}

pub async fn load_image(
    store: AsyncProgramStore,
    media: Media,
    source: MediaSource,
    kind: PreviewKind,
    picker: Arc<Picker>,
    permits: Arc<Semaphore>,
    size: Size,
) {
    async fn load_image_inner(
        media: Media,
        source: MediaSource,
        picker: Arc<Picker>,
        permits: Arc<Semaphore>,
        size: Size,
        filter: FilterType,
    ) -> Result<ImageStatus, IambError> {
        let reader = fetch_image_reader(media, source).await?;

        let permit = permits
            .acquire()
            .await
            .map_err(|err| IambError::Preview(err.to_string()))?;

        let handle = tokio::task::spawn_blocking(move || {
            let image = reader.decode().map_err(IambError::Image)?;

            SlicedProtocol::new_with_resize(&picker, image, size, Resize::Fit(Some(filter)))
                .map_err(|err| IambError::Preview(err.to_string()))
        });

        let image = handle.await.map_err(|err| IambError::Preview(err.to_string()))??;
        std::mem::drop(permit);

        Ok(ImageStatus::Loaded(Arc::new(image)))
    }
    let key = source.unique_key();

    let filter = store
        .lock()
        .await
        .application
        .settings
        .tunables
        .image_preview
        .protocol
        .filter
        .unwrap_or(FilterType::Triangle);

    let status = match load_image_inner(media, source, picker, permits, size, filter).await {
        Ok(status) => status,
        Err(err) => ImageStatus::Error(format!("{err:?}")),
    };

    let mut locked = store.lock().await;
    locked.application.previews.insert(key, kind, status);
}

pub async fn load_popup_image(
    store: AsyncProgramStore,
    media: Media,
    id: u64,
    source: MediaSource,
    picker: Arc<Picker>,
    permits: Arc<Semaphore>,
) {
    async fn inner(
        media: Media,
        source: MediaSource,
        picker: Arc<Picker>,
        permits: Arc<Semaphore>,
    ) -> Result<PopupStatus, IambError> {
        let reader = fetch_image_reader(media, source).await?;

        let permit = permits
            .acquire()
            .await
            .map_err(|err| IambError::Preview(err.to_string()))?;

        let handle = tokio::task::spawn_blocking(move || {
            let image = reader.decode().map_err(IambError::Image)?;
            Ok::<_, IambError>(picker.new_resize_protocol(image))
        });

        let proto = handle.await.map_err(|err| IambError::Preview(err.to_string()))??;
        std::mem::drop(permit);

        Ok(PopupStatus::Loaded(proto))
    }

    let status = match inner(media, source, picker, permits).await {
        Ok(status) => status,
        Err(err) => PopupStatus::Error(format!("{err}")),
    };

    let mut locked = store.lock().await;
    locked.application.previews.set_popup_status(id, status);
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tests::mock_settings;

    #[test]
    fn test_popup_stale_status_ignored() {
        let settings = mock_settings();
        let mut mgr = PreviewManager::new(&settings);

        mgr.popup = Some(ImagePopup {
            id: 2,
            label: Some("photo.png".into()),
            status: PopupStatus::Loading,
        });

        // A stale load for id=1 must not overwrite the newer popup id=2.
        mgr.set_popup_status(1, PopupStatus::Error("old".into()));
        assert!(mgr.is_popup_loading());

        // Matching id=2 updates the popup status.
        mgr.set_popup_status(2, PopupStatus::Error("network".into()));
        assert!(!mgr.is_popup_loading());
        assert!(mgr.has_popup());

        assert!(mgr.close_popup());
        assert!(!mgr.has_popup());
        assert!(!mgr.close_popup());
    }

    #[test]
    fn test_popup_render_loading_and_error() {
        let settings = mock_settings();
        let area = Rect::new(0, 0, 40, 10);

        let mut popup = ImagePopup {
            id: 0,
            label: Some("cat.png".into()),
            status: PopupStatus::Loading,
        };
        let mut buf = Buffer::empty(area);
        popup.render(area, &mut buf, &settings.theme, FilterType::Triangle);
        let text: String = buf.content().iter().map(|c| c.symbol()).collect();
        assert!(text.contains("cat.png"));
        assert!(text.contains("Loading image..."));
        assert!(text.contains("Press Esc to close"));

        popup.status = PopupStatus::Error("boom".into());
        let mut buf = Buffer::empty(area);
        popup.render(area, &mut buf, &settings.theme, FilterType::Triangle);
        let text: String = buf.content().iter().map(|c| c.symbol()).collect();
        assert!(text.contains("Failed to load image: boom"));

        let picker = Picker::halfblocks();
        let img = image::DynamicImage::new_rgb8(4, 4);
        popup.status = PopupStatus::Loaded(picker.new_resize_protocol(img));
        let mut buf = Buffer::empty(area);
        popup.render(area, &mut buf, &settings.theme, FilterType::Triangle);
        let text: String = buf.content().iter().map(|c| c.symbol()).collect();
        assert!(text.contains("cat.png"));
        assert!(text.contains("Press Esc to close"));
    }

    #[test]
    fn test_popup_clears_interior_and_preserves_outer_chat() {
        let settings = mock_settings();
        let area = Rect::new(0, 0, 60, 20);
        let popup_rect = popup_area(area);
        let mut buf = Buffer::empty(area);

        for y in area.top()..area.bottom() {
            for x in area.left()..area.right() {
                buf[(x, y)].set_symbol("X");
            }
        }

        let mut popup = ImagePopup { id: 0, label: None, status: PopupStatus::Loading };
        popup.render(area, &mut buf, &settings.theme, FilterType::Triangle);

        // Background chat text outside the centered popup stays visible.
        assert_eq!(buf[(0, 0)].symbol(), "X");
        assert_eq!(buf[(59, 19)].symbol(), "X");

        // Interior of the popup is cleared so background chat does not leak through.
        for y in popup_rect.top()..popup_rect.bottom() {
            for x in popup_rect.left()..popup_rect.right() {
                assert_ne!(buf[(x, y)].symbol(), "X");
            }
        }
    }

    #[test]
    fn test_popup_render_tiny_and_resized_areas() {
        let settings = mock_settings();
        let picker = Picker::halfblocks();

        for (w, h) in [(100, 10), (10, 100)] {
            let img = image::DynamicImage::new_rgb8(w, h);
            let mut popup = ImagePopup {
                id: 0,
                label: Some("aspect.png".into()),
                status: PopupStatus::Loaded(picker.new_resize_protocol(img)),
            };

            for area in [
                Rect::new(0, 0, 0, 0),
                Rect::new(0, 0, 5, 3),
                Rect::new(0, 0, 20, 10),
                Rect::new(0, 0, 40, 15),
                Rect::new(0, 0, 120, 40),
            ] {
                let mut buf = Buffer::empty(area);
                popup.render(area, &mut buf, &settings.theme, FilterType::Triangle);
            }
        }
    }
}
