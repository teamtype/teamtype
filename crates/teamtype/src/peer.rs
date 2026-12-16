// SPDX-FileCopyrightText: 2024 blinry <mail@blinry.org>
// SPDX-FileCopyrightText: 2024 zormit <nt4u@kpvn.de>
// SPDX-FileCopyrightText: 2026 Caleb Maclennan <caleb@alerque.com>
// SPDX-FileCopyrightText: 2026 dommi <dommihd@gmail.com>
//
// SPDX-License-Identifier: AGPL-3.0-or-later

//! This module provides a [`ConnectionManager`], which can be used to connect to other daemons.

use std::fs::{self, File};
use std::io::{Read, Write};
use std::net::SocketAddr;
use std::str::FromStr;
use std::time::Duration;

use anyhow::bail;
use anyhow::{Context, Result};
use async_trait::async_trait;
use iroh::address_lookup::DnsAddressLookup;
use iroh::address_lookup::pkarr::PkarrPublisher;
use iroh::dns::{Builder, NameserverConfig};
use iroh::endpoint::{
    Connection as IrohEndpointConnection, RecvStream, RelayMode, SendStream, presets,
};
use iroh::{Endpoint, EndpointAddr, PublicKey, RelayMap, RelayUrl, SecretKey};
use iroh_mdns_address_lookup::MdnsAddressLookup;
use postcard::{from_bytes, to_allocvec};
use tokio::sync::{mpsc, oneshot};
use tokio::time::sleep;
use tracing::debug;
use url::Url;

use self::sync::{Connection, PeerMessage, SyncActor};
use crate::config::CONFIG_DIR;
use crate::config::{Config, ProjectDir};
use crate::daemon::DocumentActorHandle;
use crate::permissions::{create_private_file, ensure_private_dir, ensure_private_file};
use crate::types::UserInterface;

mod sync;

const ALPN: &[u8] = b"/teamtype/0";

struct SecretAddress {
    endpoint_addr: EndpointAddr,
    passphrase: SecretKey,
}

impl FromStr for SecretAddress {
    type Err = anyhow::Error;

    fn from_str(s: &str) -> Result<Self> {
        let parts: Vec<&str> = s.split('#').collect();
        if parts.len() != 2 {
            bail!("Peer string must have format <endpoint_id>#<passphrase>");
        }

        let endpoint_addr = PublicKey::from_str(parts[0])?.into();
        let passphrase = SecretKey::from_str(parts[1])?;

        Ok(Self {
            endpoint_addr,
            passphrase,
        })
    }
}

enum PeerAuth {
    MyPassphrase(SecretKey),
    YourPassphrase(SecretKey),
}

pub struct ConnectionManager {
    message_tx: mpsc::Sender<EndpointMessage>,
    secret_address: String,
}

impl ConnectionManager {
    pub async fn new(
        config: &Config,
        document_handle: DocumentActorHandle,
        ui: &UserInterface,
    ) -> Result<Self> {
        let (message_tx, message_rx) = mpsc::channel(1);

        let (endpoint, my_passphrase) = Self::build_endpoint(config, ui).await?;

        let encoded_passphrase = data_encoding::HEXLOWER.encode(&my_passphrase.to_bytes());
        let secret_address = format!("{}#{}", endpoint.id(), encoded_passphrase);

        let mut actor = EndpointActor::new(
            endpoint,
            message_rx,
            message_tx.clone(),
            document_handle,
            my_passphrase,
            ui,
        );

        tokio::spawn(async move { actor.run().await });

        Ok(Self {
            message_tx,
            secret_address,
        })
    }

    #[must_use]
    pub fn secret_address(&self) -> &str {
        &self.secret_address
    }

    pub async fn connect(&self, secret_address: String) -> Result<()> {
        let (response_tx, response_rx) = oneshot::channel();

        self.message_tx
            .send(EndpointMessage::Connect {
                secret_address: SecretAddress::from_str(&secret_address)?,
                response_tx: Some(response_tx),
                previous_attempts: 0,
            })
            .await
            .expect("EndpointActor task has been killed");

        response_rx.await??;

        Ok(())
    }

    async fn build_endpoint(config: &Config, ui: &UserInterface) -> Result<(Endpoint, SecretKey)> {
        let (secret_key, my_passphrase) = Self::get_keypair(&config.project_dir);

        let mut builder = match &config.iroh_dns_server {
            Some(_) => Endpoint::builder(presets::Minimal),
            _ => Endpoint::builder(presets::N0),
        };

        builder = builder.secret_key(secret_key).alpns(vec![ALPN.to_vec()]);

        if config.local_discovery {
            ui.log("Activating local discovery of peers");
            builder = builder.address_lookup(MdnsAddressLookup::builder());
        }

        let relay_mode = match &config.iroh_relay {
            Some(iroh_relay) => {
                let relay_url = RelayUrl::from_str(iroh_relay)?;
                let relay_map = RelayMap::from(relay_url);
                RelayMode::Custom(relay_map)
            }
            _ => RelayMode::Default,
        };
        builder = builder.relay_mode(relay_mode);

        let mut iroh_dns_address_lookup_builder = config
            .iroh_dns_domain
            .as_ref()
            .map_or_else(DnsAddressLookup::n0_dns, |iroh_dns_domain| {
                DnsAddressLookup::builder(iroh_dns_domain.clone())
            });
        if let Some(iroh_dns_server) = &config.iroh_dns_server {
            let iroh_dns_server_addr: SocketAddr = iroh_dns_server
                .parse()
                .expect("Expected 'ip:port' format for custom iroh DNS server");
            let iroh_dns_resolver = Builder::default()
                .add_nameserver_config(
                    NameserverConfig::udp(iroh_dns_server_addr.ip())
                        .with_port(iroh_dns_server_addr.port()),
                )
                .build();

            iroh_dns_address_lookup_builder =
                iroh_dns_address_lookup_builder.dns_resolver(iroh_dns_resolver);
        }
        builder = builder.clear_address_lookup();
        builder = builder.address_lookup(iroh_dns_address_lookup_builder);

        let iroh_pkarr_lookup = match &config.iroh_pkarr_relay {
            Some(iroh_pkarr_relay) => {
                let iroh_pkarr_relay_url = Url::parse(iroh_pkarr_relay)?;
                PkarrPublisher::builder(iroh_pkarr_relay_url)
            }
            _ => PkarrPublisher::n0_dns(),
        };
        builder = builder.address_lookup(iroh_pkarr_lookup);

        let endpoint = builder.bind().await?;

        Ok((endpoint, my_passphrase))
    }

    fn get_keypair(project_dir: &ProjectDir) -> (SecretKey, SecretKey) {
        let config_dir = project_dir.join(CONFIG_DIR);
        ensure_private_dir(&config_dir).expect("Refusing to create a key in non-private directory");
        let keyfile = config_dir.join("key");
        if keyfile.exists() {
            let metadata =
                fs::metadata(&keyfile).expect("Expected to have access to metadata of the keyfile");

            ensure_private_file(keyfile.as_path()).expect("For security reasons, please make sure to set the key file to user-readable only (set the permissions to 600).");

            assert!(
                metadata.len() == 64,
                "Your keyfile is not 64 bytes long. This is a sign that it was created by a Teamtype version older than 0.7.0, which is not compatible. Please remove .teamtype/key, and try again."
            );

            debug!("Re-using existing keypair.");
            let mut file = File::open(keyfile).expect("Failed to open key file");

            let mut secret_key = [0; 32];
            file.read_exact(&mut secret_key)
                .expect("Failed to read from key file");

            let mut passphrase = [0; 32];
            file.read_exact(&mut passphrase)
                .expect("Failed to read from key file");

            (
                SecretKey::from_bytes(&secret_key),
                SecretKey::from_bytes(&passphrase),
            )
        } else {
            debug!("Generating new keypair.");
            let secret_key = SecretKey::generate();
            let passphrase = SecretKey::generate();

            let mut file = create_private_file(keyfile)
                .expect("Should have been able to create key file that did not exist before");

            file.write_all(&secret_key.to_bytes())
                .expect("Failed to write to key file");
            file.write_all(&passphrase.to_bytes())
                .expect("Failed to write to key file");

            (secret_key, passphrase)
        }
    }
}

enum EndpointMessage {
    // Instruct the endpoint to connect to a new peer.
    Connect {
        // All information we need to connect to another peer.
        secret_address: SecretAddress,
        // On connection success, this channel will be pinged.
        // Used for the initial connection, where we want to fail if connecting fails.
        response_tx: Option<oneshot::Sender<Result<()>>>,
        // How many times have we already attempted to connect?
        previous_attempts: usize,
    },
}

// Owns the Iroh endpoint, accepts incoming connections, and can be instructed to connect to
// another daemon.
struct EndpointActor {
    endpoint: Endpoint,
    message_rx: mpsc::Receiver<EndpointMessage>,
    message_tx: mpsc::Sender<EndpointMessage>,
    document_handle: DocumentActorHandle,
    my_passphrase: SecretKey,
    ui: UserInterface,
}

impl EndpointActor {
    fn new(
        endpoint: Endpoint,
        message_rx: mpsc::Receiver<EndpointMessage>,
        message_tx: mpsc::Sender<EndpointMessage>,
        document_handle: DocumentActorHandle,
        my_passphrase: SecretKey,
        ui: &UserInterface,
    ) -> Self {
        Self {
            endpoint,
            message_rx,
            message_tx,
            document_handle,
            my_passphrase,
            ui: ui.clone(),
        }
    }

    async fn handle_message(&self, message: EndpointMessage) -> Result<()> {
        match message {
            EndpointMessage::Connect {
                secret_address,
                response_tx,
                previous_attempts,
            } => {
                let endpoint_addr = secret_address.endpoint_addr.clone();
                let connect_result = self.endpoint.connect(endpoint_addr, ALPN).await;
                let conn = match connect_result {
                    Ok(conn) => conn,
                    Err(err) => {
                        if let Some(response_tx) = response_tx {
                            response_tx
                                .send(Err(err.into()))
                                .expect("Connect receiver dropped");
                        }
                        Self::reconnect(
                            self.message_tx.clone(),
                            secret_address,
                            previous_attempts,
                            &self.ui,
                        )
                        .await
                        .expect("Failed to initiate reconnection");
                        // Not really Ok, but Ok enough.
                        return Ok(());
                    }
                };

                let endpoint_id = conn.remote_id();
                self.ui.inform(&format!("Connected to peer: {endpoint_id}"));

                if let Some(response_tx) = response_tx {
                    response_tx.send(Ok(())).expect("Connect receiver dropped");
                }

                let document_handle_clone = self.document_handle.clone();
                let message_tx_clone = self.message_tx.clone();
                tokio::spawn({
                    let ui = self.ui.clone();
                    async move {
                        if let Err(err) = Self::handle_peer(
                            document_handle_clone,
                            conn,
                            PeerAuth::YourPassphrase(secret_address.passphrase.clone()),
                        )
                        .await
                        {
                            debug!("Error while handling a peer: {:?}", err);
                        }
                        Self::reconnect(message_tx_clone, secret_address, 0, &ui)
                            .await
                            .expect("Failed to initiate reconnection");
                    }
                });
            }
        }
        Ok(())
    }

    async fn reconnect(
        message_tx: mpsc::Sender<EndpointMessage>,
        secret_address: SecretAddress,
        previous_attempts: usize,
        ui: &UserInterface,
    ) -> Result<()> {
        // Only log at "info" level if this is the first reconnection attempt.
        let endpoint_id = secret_address.endpoint_addr.id;
        if previous_attempts == 0 {
            ui.inform(&format!(
                "Connection to peer {endpoint_id} lost, will keep trying to reconnect..."
            ));
        } else {
            sleep(Duration::from_secs(10)).await;
            debug!("Making another attempt to connect to peer {endpoint_id}...");
        }
        // We don't need to be notified, so we don't need to use the response channel.
        message_tx
            .send(EndpointMessage::Connect {
                secret_address,
                response_tx: None,
                previous_attempts: previous_attempts + 1,
            })
            .await?;
        Ok(())
    }

    async fn run(&mut self) {
        loop {
            tokio::select! {
                maybe_incoming = self.endpoint.accept() => {
                    match maybe_incoming {
                        Some(incoming) => {
                            match incoming.await {
                                Ok(conn) => {
                                    self.handle_incoming_connection(conn);
                                }
                                Err(err) => {
                                    debug!("Error while accepting peer connection: {err}");
                                }
                            }
                        }
                        None => {
                            // Endpoint was closed. Let's shut down.
                            break
                        }
                    }
                }
                maybe_message = self.message_rx.recv() => {
                    match maybe_message {
                        Some(message) => {
                            self.handle_message(message).await.expect("Failed to handle endpoint message");
                        }
                        None => {
                            // Our message channel was closed? Let's shut down.
                            break
                        }
                    }
                }
            }
        }
    }

    fn handle_incoming_connection(&self, conn: IrohEndpointConnection) {
        let endpoint_id = conn.remote_id();

        self.ui.inform(&format!("Peer connected: {endpoint_id}"));

        let my_passphrase_clone = self.my_passphrase.clone();
        let document_handle_clone = self.document_handle.clone();
        tokio::spawn({
            let ui = self.ui.clone();
            async move {
                if let Err(err) = Self::handle_peer(
                    document_handle_clone,
                    conn,
                    PeerAuth::MyPassphrase(my_passphrase_clone),
                )
                .await
                {
                    ui.warn(&format!("Incoming connection failed: {err}"));
                }
                ui.inform(&format!("Peer disconnected: {endpoint_id}"));
            }
        });
    }

    async fn handle_peer(
        document_handle: DocumentActorHandle,
        conn: IrohEndpointConnection,
        auth: PeerAuth,
    ) -> Result<()> {
        let stream = PeerMessageStream::new(conn, auth).await?;
        let syncer = SyncActor::new(document_handle, Box::new(stream));
        syncer.run().await
    }
}

// Sends/receives PeerMessages through an Iroh connection.
struct PeerMessageStream {
    send: SendStream,
    message_rx: mpsc::Receiver<Result<PeerMessage>>,
}

impl PeerMessageStream {
    async fn new(conn: IrohEndpointConnection, auth: PeerAuth) -> Result<Self> {
        let (send, receive) = match auth {
            PeerAuth::YourPassphrase(passphrase) => {
                let (mut send, recv) = conn.open_bi().await?;

                send.write_all(&passphrase.to_bytes()).await?;

                (send, recv)
            }
            PeerAuth::MyPassphrase(passphrase) => {
                let (send, mut recv) = conn.accept_bi().await?;

                let mut received_passphrase = [0; 32];
                recv.read_exact(&mut received_passphrase).await?;

                // Guard against timing attacks.
                if !constant_time_eq::constant_time_eq(&received_passphrase, &passphrase.to_bytes())
                {
                    bail!("Peer provided incorrect passphrase.");
                }

                (send, recv)
            }
        };

        let (message_tx, message_rx) = mpsc::channel(1);

        tokio::spawn(async move {
            let _ = Self::read_loop(receive, message_tx).await;
        });

        Ok(Self { send, message_rx })
    }

    async fn read_loop(
        mut receive: RecvStream,
        message_tx: mpsc::Sender<Result<PeerMessage>>,
    ) -> Result<()> {
        loop {
            let result = Self::read_next(&mut receive).await;

            message_tx.send(result).await?;
        }
    }

    async fn read_next(receive: &mut RecvStream) -> Result<PeerMessage> {
        let mut message_len_buf = [0; 4];
        receive.read_exact(&mut message_len_buf).await?;
        let byte_count = u32::from_be_bytes(message_len_buf);

        let mut bytes = vec![0; byte_count as usize];
        receive.read_exact(&mut bytes).await?;
        from_bytes(&bytes).context("Failed to convert bytes to PeerMessage")
    }
}

#[async_trait]
impl Connection<PeerMessage> for PeerMessageStream {
    async fn send(&mut self, message: PeerMessage) -> Result<()> {
        let bytes: Vec<u8> =
            to_allocvec(&message).context("Failed to convert PeerMessage to bytes")?;
        let byte_count =
            u32::try_from(bytes.len()).expect("Converting a length to u32 should work");

        self.send.write_all(&byte_count.to_be_bytes()).await?;
        self.send.write_all(&bytes).await?;

        Ok(())
    }

    async fn next(&mut self) -> Result<PeerMessage> {
        self.message_rx
            .recv()
            .await
            .context("Failed to await next peer message")?
    }
}
