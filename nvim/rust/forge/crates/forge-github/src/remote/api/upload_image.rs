//! Upload only the image bytes captured by the editor's drop action.

use std::fs::{self, File};
use std::io::Read;
use std::path::{Path, PathBuf};

use reqwest::{Method, Url};
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use super::{ApiEndpoint, ApiRequest, DEFAULT_ACCEPT, GithubClient};
use crate::error::{Context, Result, bail, ensure};
use crate::model::GithubRepositoryId;

#[derive(Deserialize)]
struct Repository {
    id: u64,
    full_name: String,
}

/// A GitHub attachment link suitable for insertion into a Markdown image.
#[derive(Deserialize, Serialize)]
pub struct UploadedImage {
    url: String,
}

struct Image {
    name: String,
    media_type: &'static str,
    bytes: Vec<u8>,
}

impl GithubClient {
    /// Upload a dropped file to github.com only if its SHA-256 still matches the drop.
    pub async fn upload_image(
        &self,
        repository: &GithubRepositoryId,
        path: PathBuf,
        digest: String,
    ) -> Result<UploadedImage> {
        ensure!(
            repository.hostname() == "github.com",
            "image uploads require github.com"
        );
        let image = tokio::task::spawn_blocking(move || Image::read(&path, &digest)).await??;
        let name = repository.repository_name();
        let lookup = ApiRequest::get(repository.hostname(), format!("repos/{name}"));
        let target: Repository = self.send(lookup, |response| response.into_json()).await??;
        ensure!(
            target.id != 0 && target.full_name.eq_ignore_ascii_case(&name),
            "GitHub returned a different repository for image upload"
        );
        let uploaded: UploadedImage = self
            .send(image.request(target.id), |response| response.into_json())
            .await??;
        ensure!(
            uploaded.valid_url(),
            "GitHub returned an invalid attachment URL"
        );
        Ok(uploaded)
    }
}

impl Image {
    fn read(path: &Path, digest: &str) -> Result<Self> {
        ensure!(
            path.is_absolute() && fs::symlink_metadata(path)?.is_file(),
            "drop an absolute path to a regular image file"
        );
        let name = path
            .file_name()
            .and_then(|name| name.to_str())
            .context("invalid image filename")?;
        let mut file = File::open(path).context("open dropped image")?;
        ensure!(file.metadata()?.is_file(), "expected a regular image file");
        let mut bytes = Vec::new();
        file.read_to_end(&mut bytes).context("read dropped image")?;
        ensure!(
            format!("{:x}", Sha256::digest(&bytes)) == digest,
            "image changed since it was dropped, drop it again"
        );
        let extension = path
            .extension()
            .and_then(|value| value.to_str())
            .unwrap_or_default();
        let media_type = match extension.to_ascii_lowercase().as_str() {
            "png"
                if bytes.starts_with(b"\x89PNG\r\n\x1a\n\0\0\0\rIHDR")
                    && bytes.ends_with(b"IEND\xaeB\x60\x82") =>
            {
                "image/png"
            }
            "jpg" | "jpeg"
                if bytes.starts_with(b"\xff\xd8\xff") && bytes.ends_with(b"\xff\xd9") =>
            {
                "image/jpeg"
            }
            "gif"
                if (bytes.starts_with(b"GIF87a") || bytes.starts_with(b"GIF89a"))
                    && bytes.len() > 13
                    && bytes.last() == Some(&0x3b) =>
            {
                "image/gif"
            }
            "webp"
                if bytes.starts_with(b"RIFF")
                    && bytes.len() > 20
                    && matches!(&bytes[8..16], b"WEBPVP8 " | b"WEBPVP8L" | b"WEBPVP8X")
                    && bytes[4..8] == u32::try_from(bytes.len() - 8)?.to_le_bytes() =>
            {
                "image/webp"
            }
            _ => bail!("expected a PNG, JPEG, GIF or WebP image matching its extension"),
        };
        Ok(Self {
            name: name.into(),
            media_type,
            bytes,
        })
    }

    fn request(self, repository_id: u64) -> ApiRequest {
        let mut url = Url::parse("https://uploads.github.com/user-attachments/assets")
            .expect("static GitHub attachment URL");
        url.query_pairs_mut()
            .append_pair("name", &self.name)
            .append_pair("content_type", self.media_type)
            .append_pair("repository_id", &repository_id.to_string());
        ApiRequest {
            hostname: "github.com".into(),
            method: Method::POST,
            endpoint: ApiEndpoint::Attachment(url),
            body: Some(self.bytes),
            accept: DEFAULT_ACCEPT,
        }
    }
}

impl UploadedImage {
    fn valid_url(&self) -> bool {
        self.url
            .strip_prefix("https://github.com/user-attachments/assets/")
            .is_some_and(|id| {
                !id.is_empty()
                    && id
                        .bytes()
                        .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-')
            })
    }
}

// Inspect the wire request before the authenticated HTTPS boundary.
#[cfg(test)]
mod tests {
    use super::*;

    const GIF: &[u8] =
        b"GIF89a\x01\0\x01\0\x80\0\0\0\0\0\xff\xff\xff,\0\0\0\0\x01\0\x01\0\0\x02\x02D\x01\0\x3b";

    #[test]
    fn upload_uses_the_verified_snapshot_and_encodes_only_the_basename() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("a &b.GIF");
        fs::write(&path, GIF).unwrap();
        let digest = format!("{:x}", Sha256::digest(GIF));
        let image = Image::read(&path, &digest).unwrap();
        let mut changed = GIF.to_vec();
        changed[13] = 1;
        fs::write(&path, changed).unwrap();
        assert!(Image::read(&path, &digest).is_err());
        let request = image.request(42);
        assert_eq!(
            request.url(),
            "https://uploads.github.com/user-attachments/assets?name=a+%26b.GIF&content_type=image%2Fgif&repository_id=42"
        );
        assert_eq!(request.body.as_deref(), Some(GIF));
    }

    #[test]
    fn reject_mismatched_formats_even_when_the_digest_matches() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("image.png");
        fs::write(&path, GIF).unwrap();
        assert!(Image::read(&path, &format!("{:x}", Sha256::digest(GIF))).is_err());
        assert!(Image::read(directory.path(), "").is_err());
    }

    #[test]
    fn reject_non_attachment_links_and_markdown_injection() {
        let valid = |url: &str| UploadedImage { url: url.into() }.valid_url();
        assert!(valid("https://github.com/user-attachments/assets/abc-123"));
        assert!(!valid(
            "https://github.com.example/user-attachments/assets/abc"
        ));
        assert!(!valid(
            "https://github.com/user-attachments/assets/abc)![x](other"
        ));
        assert!(!valid(
            "https://github.com/user-attachments/assets/../other"
        ));
    }
}
