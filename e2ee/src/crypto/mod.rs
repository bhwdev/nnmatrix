pub mod backup;
pub mod counts;
pub mod decrypt;
pub mod device;
pub mod encrypt;
pub mod machine;
pub mod media;
pub mod recovery;
pub mod repair;
pub mod rooms;
pub mod sss;
pub mod ssss;
pub mod sync;
pub mod verify;

/// The most PBKDF2 rounds nnmatrix-e2ee derives a key with, wherever the
/// count comes from someone else: a key export's header, the passphrase
/// description of a secret storage key in account data. Either asks for up
/// to 2^32 rounds, hours of CPU. Element writes 500,000.
pub(crate) const MAX_PBKDF2_ROUNDS: u32 = 10_000_000;
