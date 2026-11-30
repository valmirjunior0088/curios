use {
    curios_abi::{Handle, TokenMint},
    std::collections::HashMap,
};

/// A host's handle table: a [`TokenMint`] paired with the live-handle map keyed by minted token bytes, generic over the host's resource type `T`. Each host wraps one in a `Mutex` so a mint (take the next token, file the resource) is atomic. The mint's counter never wraps, so a token is never reused — a closed handle's bytes are removed and never minted again, making use-after-close a loud miss rather than a silent alias. The map tracks live handles only, so it is sized by what is currently open, not by how many were ever opened.
pub struct Table<T> {
    tokens: TokenMint,
    map: HashMap<Vec<u8>, T>,
}

impl<T> Table<T> {
    /// A fresh table: a mint seeded one past the stdio tokens, no live handles.
    pub fn new() -> Self {
        Self {
            tokens: TokenMint::new(),
            map: HashMap::new(),
        }
    }

    /// Mint a fresh handle for `resource` and file the resource under its token bytes. The bytes are the handle the guest shuttles back; `handle_close` removes them and the mint never reproduces them.
    pub fn mint(&mut self, resource: T) -> Handle {
        let bytes = self.tokens.mint();
        self.map.insert(bytes.clone(), resource);

        Handle::Other(bytes)
    }

    pub fn get(&self, handle: &Handle) -> Option<&T> {
        self.map.get(&handle.bytes())
    }

    pub fn remove(&mut self, handle: &Handle) -> Option<T> {
        self.map.remove(&handle.bytes())
    }
}

impl<T> Default for Table<T> {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests;
