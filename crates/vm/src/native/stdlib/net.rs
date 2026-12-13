use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{
            expect_num_args, pop_or_null, resolve_host, resolve_int, resolve_list, resolve_str,
        },
    },
    value::{GcVec, RuntimeValue},
};
use rustls::pki_types::pem::PemObject;
use rustls::pki_types::{CertificateDer, PrivateKeyDer, ServerName};
use rustls::server::ServerConfig;
use rustls::{ClientConfig, ClientConnection, RootCertStore, ServerConnection, StreamOwned};
use std::net::{Shutdown, TcpListener, TcpStream, ToSocketAddrs};
use std::sync::{Arc, OnceLock};
use std::time::Duration;
use std::{collections::HashMap, fmt::Debug, net::SocketAddr};
use std::{
    hash::{Hash, Hasher},
    io::{Read, Write},
};
use ustr::Ustr;
use wasm_sync::Mutex;

fn port_redirects() -> &'static Mutex<HashMap<String, isize>> {
    static REDIRECTS: OnceLock<Mutex<HashMap<String, isize>>> = OnceLock::new();
    REDIRECTS.get_or_init(|| Mutex::new(HashMap::new()))
}

fn key_for(host: &str, port: isize) -> String {
    format!("{host}:{port}")
}

pub enum HostStream {
    Tcp(TcpStream),
    Tls(Box<StreamOwned<ClientConnection, TcpStream>>),
    TlsServer(Box<StreamOwned<ServerConnection, TcpStream>>),
    Empty,
}

impl Debug for HostStream {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            HostStream::Tcp(_) => f.write_str("HostStream::Tcp(...)"),
            HostStream::Tls(_) => f.write_str("HostStream::Tls(...)"),
            HostStream::TlsServer(_) => f.write_str("HostStream::TlsServer(...)"),
            HostStream::Empty => f.write_str("HostStream::Empty"),
        }
    }
}

fn closed_stream() -> std::io::Error {
    std::io::Error::new(std::io::ErrorKind::NotConnected, "stream is closed")
}

impl HostStream {
    fn local_addr(&self) -> std::io::Result<SocketAddr> {
        match self {
            HostStream::Tcp(s) => s.local_addr(),
            HostStream::Tls(s) => s.sock.local_addr(),
            HostStream::TlsServer(s) => s.sock.local_addr(),
            HostStream::Empty => Err(closed_stream()),
        }
    }

    fn peer_addr(&self) -> std::io::Result<SocketAddr> {
        match self {
            HostStream::Tcp(s) => s.peer_addr(),
            HostStream::Tls(s) => s.sock.peer_addr(),
            HostStream::TlsServer(s) => s.sock.peer_addr(),
            HostStream::Empty => Err(closed_stream()),
        }
    }

    fn shutdown(&mut self, how: Shutdown) -> std::io::Result<()> {
        match self {
            HostStream::Tcp(s) => s.shutdown(how),
            HostStream::Tls(s) => {
                s.conn.send_close_notify();
                s.sock.shutdown(how)
            }
            HostStream::TlsServer(s) => {
                s.conn.send_close_notify();
                s.sock.shutdown(how)
            }
            HostStream::Empty => Ok(()),
        }
    }

    fn set_timeout(&mut self, timeout: Option<Duration>) -> std::io::Result<()> {
        match self {
            HostStream::Tcp(s) => {
                s.set_read_timeout(timeout)?;
                s.set_write_timeout(timeout)
            }
            HostStream::Tls(s) => {
                s.sock.set_read_timeout(timeout)?;
                s.sock.set_write_timeout(timeout)
            }
            HostStream::TlsServer(s) => {
                s.sock.set_read_timeout(timeout)?;
                s.sock.set_write_timeout(timeout)
            }
            HostStream::Empty => Ok(()),
        }
    }
}

impl Read for HostStream {
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        match self {
            HostStream::Tcp(s) => s.read(buf),
            HostStream::Tls(s) => s.read(buf),
            HostStream::TlsServer(s) => s.read(buf),
            HostStream::Empty => Err(closed_stream()),
        }
    }
}

impl Write for HostStream {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        match self {
            HostStream::Tcp(s) => s.write(buf),
            HostStream::Tls(s) => s.write(buf),
            HostStream::TlsServer(s) => s.write(buf),
            HostStream::Empty => Err(closed_stream()),
        }
    }

    fn flush(&mut self) -> std::io::Result<()> {
        match self {
            HostStream::Tcp(s) => s.flush(),
            HostStream::Tls(s) => s.flush(),
            HostStream::TlsServer(s) => s.flush(),
            HostStream::Empty => Ok(()),
        }
    }
}

#[derive(Debug)]
pub struct HostTcpStream(pub HostStream);

impl Hash for HostTcpStream {
    fn hash<H: Hasher>(&self, state: &mut H) {
        if let Ok(x) = self.0.local_addr() {
            x.hash(state)
        }

        if let Ok(x) = self.0.peer_addr() {
            x.hash(state)
        }
    }
}

impl From<TcpStream> for HostTcpStream {
    fn from(value: TcpStream) -> Self {
        Self(HostStream::Tcp(value))
    }
}

impl From<StreamOwned<ClientConnection, TcpStream>> for HostTcpStream {
    fn from(value: StreamOwned<ClientConnection, TcpStream>) -> Self {
        Self(HostStream::Tls(Box::new(value)))
    }
}

#[derive(Debug)]
pub struct HostTcpListener {
    pub listener: Option<TcpListener>,
    pub closed: bool,
}

impl Hash for HostTcpListener {
    fn hash<H: Hasher>(&self, state: &mut H) {
        if let Some(listener) = &self.listener
            && let Ok(x) = listener.local_addr()
        {
            x.hash(state)
        }
    }
}

impl From<TcpListener> for HostTcpListener {
    fn from(value: TcpListener) -> Self {
        Self {
            listener: Some(value),
            closed: false,
        }
    }
}

pub struct TcpReadExact;

impl NativeFunction for TcpReadExact {
    fn name(&self) -> String {
        String::from("net.tcp_read_exact")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let len = resolve_int(env, pop_or_null(&mut args))?;
        let stream = resolve_host(env, pop_or_null(&mut args))?;

        let mut buf = vec![0u8; len.max(0).cast_unsigned()];

        let result = {
            let mut guard = stream.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

            let stream = guard
                .as_any_mut()
                .downcast_mut::<HostTcpStream>()
                .ok_or_else(|| RuntimeError::Io(String::from("Downcasted to wrong type")))?;

            (|| -> Result<String, String> {
                let mut filled = 0usize;

                while filled < buf.len() {
                    match stream.0.read(&mut buf[filled..]) {
                        Ok(0) => {
                            return Err(format!(
                                "unexpected eof after {} of {} bytes",
                                filled,
                                buf.len()
                            ));
                        }
                        Ok(n) => filled += n,
                        Err(e)
                            if matches!(
                                e.kind(),
                                std::io::ErrorKind::WouldBlock | std::io::ErrorKind::TimedOut
                            ) =>
                        {
                            return Err(format!("failed to read from tcp stream: {e}"));
                        }
                        Err(e) => return Err(format!("failed to read from tcp stream: {e}")),
                    }
                }

                Ok(String::from_utf8_lossy(&buf).to_string())
            })()
        };

        Ok(RuntimeValue::result(
            result.map(|text| RuntimeValue::Str(Ustr::from(&text))),
        ))
    }
}

pub struct TcpConnect;

impl NativeFunction for TcpConnect {
    fn name(&self) -> String {
        String::from("net.tcp_connect")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let port = resolve_int(env, pop_or_null(&mut args))?;
        let host = resolve_str(env, pop_or_null(&mut args))?.to_string();

        let remapped_port = {
            let key = key_for(host.as_str(), port);
            port_redirects()
                .lock()
                .ok()
                .and_then(|x| x.get(&key).copied())
                .unwrap_or(port)
        };

        let addr = format!("{}:{}", host, remapped_port);

        let result = (|| -> Result<RuntimeValue, String> {
            let stream = TcpStream::connect(addr.as_str())
                .map_err(|e| format!("failed to connect to {addr}: {e}"))?;

            stream
                .set_nonblocking(false)
                .map_err(|e| format!("failed to configure tcp stream {addr}: {e}"))?;

            Ok(RuntimeValue::Host(Arc::new(Mutex::new(
                HostTcpStream::from(stream),
            ))))
        })();

        Ok(RuntimeValue::result(result))
    }
}

fn tls_config() -> Result<Arc<ClientConfig>, String> {
    static CONFIG: OnceLock<Result<Arc<ClientConfig>, String>> = OnceLock::new();

    CONFIG
        .get_or_init(|| {
            let mut roots = RootCertStore::empty();
            let certs = rustls_native_certs::load_native_certs();

            for cert in certs.certs {
                roots
                    .add(cert)
                    .map_err(|e| format!("failed to load native root certificate: {e}"))?;
            }

            if roots.is_empty() {
                return Err("no native root certificates found".to_string());
            }

            Ok(Arc::new(
                ClientConfig::builder_with_provider(
                    rustls::crypto::aws_lc_rs::default_provider().into(),
                )
                .with_safe_default_protocol_versions()
                .map_err(|e| format!("failed to configure tls protocol versions: {e}"))?
                .with_root_certificates(roots)
                .with_no_client_auth(),
            ))
        })
        .clone()
}

fn tls_connect_inner(
    host: &str,
    port: isize,
    timeout: Option<Duration>,
) -> Result<RuntimeValue, String> {
    let port = {
        let key = key_for(host, port);
        port_redirects()
            .lock()
            .ok()
            .and_then(|x| x.get(&key).copied())
            .unwrap_or(port)
    };

    let addr = format!("{}:{}", host, port);

    let mut tcp = match timeout {
        Some(timeout) => {
            let mut last_err = String::from("no address resolved");
            let mut resolved = false;
            let mut stream = None;

            for socket_addr in addr
                .to_socket_addrs()
                .map_err(|e| format!("failed to resolve {}: {}", addr, e))?
            {
                resolved = true;

                match TcpStream::connect_timeout(&socket_addr, timeout) {
                    Ok(s) => {
                        stream = Some(s);
                        break;
                    }
                    Err(e) => last_err = format!("failed to connect to {}: {}", addr, e),
                }
            }

            match stream {
                Some(stream) => stream,
                _ => {
                    if !resolved {
                        return Err(format!("failed to resolve {}", addr));
                    }

                    return Err(last_err);
                }
            }
        }
        _ => TcpStream::connect(addr.as_str())
            .map_err(|e| format!("failed to connect to {}: {}", addr, e))?,
    };

    tcp.set_nonblocking(false)
        .map_err(|e| format!("failed to configure tcp stream {}: {}", addr, e))?;

    let config = tls_config()?;

    let server_name = ServerName::try_from(host.to_string())
        .map_err(|e| format!("invalid tls server name '{}': {}", host, e))?;

    let mut conn = ClientConnection::new(config, server_name)
        .map_err(|e| format!("failed to create tls connection to {}: {}", addr, e))?;

    conn.complete_io(&mut tcp)
        .map_err(|e| format!("tls handshake with {} failed: {}", addr, e))?;

    Ok(RuntimeValue::Host(Arc::new(Mutex::new(
        HostTcpStream::from(StreamOwned::new(conn, tcp)),
    ))))
}

pub struct TlsConnect;

impl NativeFunction for TlsConnect {
    fn name(&self) -> String {
        String::from("net.tls_connect")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let port = resolve_int(env, pop_or_null(&mut args))?;
        let host = resolve_str(env, pop_or_null(&mut args))?.to_string();

        Ok(RuntimeValue::result(tls_connect_inner(&host, port, None)))
    }
}

pub struct TlsConnectTimeout;

impl NativeFunction for TlsConnectTimeout {
    fn name(&self) -> String {
        String::from("net.tls_connect_timeout")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[3])?;

        let timeout_ms = resolve_int(env, pop_or_null(&mut args))?;
        let port = resolve_int(env, pop_or_null(&mut args))?;
        let host = resolve_str(env, pop_or_null(&mut args))?.to_string();

        Ok(RuntimeValue::result(tls_connect_inner(
            &host,
            port,
            Some(Duration::from_millis(timeout_ms.max(0) as u64)),
        )))
    }
}

fn tls_server_config(cert: &str, key: &str) -> Result<Arc<ServerConfig>, String> {
    let certs = CertificateDer::pem_slice_iter(cert.as_bytes())
        .collect::<Result<Vec<_>, _>>()
        .map_err(|e| format!("failed to parse tls certificate: {e}"))?;

    if certs.is_empty() {
        return Err("tls certificate contained no certificates".to_string());
    }

    let key = PrivateKeyDer::from_pem_slice(key.as_bytes())
        .map_err(|e| format!("failed to parse tls private key: {e}"))?;

    let config = ServerConfig::builder_with_provider(
        rustls::crypto::aws_lc_rs::default_provider().into(),
    )
    .with_safe_default_protocol_versions()
    .map_err(|e| format!("failed to configure tls protocol versions: {e}"))?
    .with_no_client_auth()
    .with_single_cert(certs, key)
    .map_err(|e| format!("failed to configure tls server certificate: {e}"))?;

    Ok(Arc::new(config))
}

fn tls_accept(stream: &mut HostStream, cert: &str, key: &str) -> Result<(), String> {
    let config = tls_server_config(cert, key)?;

    let old = std::mem::replace(stream, HostStream::Empty);

    let mut tcp = match old {
        HostStream::Tcp(tcp) => tcp,
        other => {
            *stream = other;
            return Err("tls_accept requires a plain tcp stream".to_string());
        }
    };

    let mut conn = ServerConnection::new(config)
        .map_err(|e| format!("failed to create tls server connection: {e}"))?;

    match conn.complete_io(&mut tcp) {
        Ok(_) => {
            *stream = HostStream::TlsServer(Box::new(StreamOwned::new(conn, tcp)));
            Ok(())
        }
        Err(e) => {
            *stream = HostStream::Tcp(tcp);
            Err(format!("tls handshake failed: {e}"))
        }
    }
}

pub struct TlsAccept;

impl NativeFunction for TlsAccept {
    fn name(&self) -> String {
        String::from("net.tls_accept")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[3])?;

        let key = resolve_str(env, pop_or_null(&mut args))?.to_string();
        let cert = resolve_str(env, pop_or_null(&mut args))?.to_string();
        let stream = resolve_host(env, pop_or_null(&mut args))?;

        let result = {
            let mut guard = stream.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

            let stream = guard
                .as_any_mut()
                .downcast_mut::<HostTcpStream>()
                .ok_or_else(|| RuntimeError::Io(String::from("Downcasted to wrong type")))?;

            tls_accept(&mut stream.0, &cert, &key).map(|_| RuntimeValue::Null)
        };

        Ok(RuntimeValue::result(result))
    }
}

pub struct TcpListen;

impl NativeFunction for TcpListen {
    fn name(&self) -> String {
        String::from("net.tcp_listen")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let port = resolve_int(env, pop_or_null(&mut args))?;
        let host = resolve_str(env, pop_or_null(&mut args))?.to_string();
        let addr = format!("{}:{}", host, port);

        let result = (|| -> Result<RuntimeValue, String> {
            let socket_addr = addr
                .to_socket_addrs()
                .map_err(|e| format!("failed to resolve {addr}: {e}"))?
                .next()
                .ok_or_else(|| "no socket address resolved".to_string())?;

            let domain = if socket_addr.is_ipv4() {
                socket2::Domain::IPV4
            } else {
                socket2::Domain::IPV6
            };

            let socket =
                socket2::Socket::new(domain, socket2::Type::STREAM, Some(socket2::Protocol::TCP))
                    .map_err(|e| e.to_string())?;

            socket.set_reuse_address(true).map_err(|e| e.to_string())?;

            let requested = socket_addr;
            let bind_result = socket.bind(&requested.into());

            if let Err(err) = bind_result {
                if err.kind() == std::io::ErrorKind::AddrInUse {
                    let fallback_addr = format!("{}:0", host);

                    let fallback = fallback_addr
                        .to_socket_addrs()
                        .map_err(|e| format!("failed to resolve {fallback_addr}: {e}"))?
                        .next()
                        .ok_or_else(|| "no fallback socket address resolved".to_string())?;

                    socket.bind(&fallback.into()).map_err(|e| e.to_string())?;
                } else {
                    return Err(err.to_string());
                }
            }

            socket.listen(128).map_err(|e| e.to_string())?;

            let listener: TcpListener = socket.into();
            listener
                .set_nonblocking(true)
                .map_err(|e| format!("failed to configure tcp listener {addr}: {e}"))?;

            if let Ok(local_addr) = listener.local_addr()
                && let Ok(mut redirects) = port_redirects().try_lock()
            {
                let key = key_for(host.as_str(), port);

                if local_addr.port() as isize != port {
                    redirects.insert(key, local_addr.port() as isize);
                } else {
                    redirects.remove(&key);
                }
            }

            Ok(RuntimeValue::Host(Arc::new(Mutex::new(
                HostTcpListener::from(listener),
            ))))
        })();

        Ok(RuntimeValue::result(result))
    }
}

pub struct TcpAccept;

impl NativeFunction for TcpAccept {
    fn name(&self) -> String {
        String::from("net.tcp_accept")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let listener = resolve_host(env, pop_or_null(&mut args))?;

        let result = loop {
            let attempt = {
                let mut guard = listener
                    .lock()
                    .map_err(|e| RuntimeError::Io(e.to_string()))?;

                let listener = guard
                    .as_any_mut()
                    .downcast_mut::<HostTcpListener>()
                    .ok_or_else(|| RuntimeError::Io(String::from("Downcasted to wrong type")))?;

                if listener.closed {
                    None
                } else {
                    listener.listener.as_ref().map(|l| l.accept())
                }
            };

            match attempt {
                None => break Err("tcp listener is closed".to_string()),
                Some(Ok((stream, _))) => {
                    break Ok(RuntimeValue::Host(Arc::new(Mutex::new(
                        HostTcpStream::from(stream),
                    ))));
                }
                Some(Err(e)) if e.kind() == std::io::ErrorKind::WouldBlock => {
                    std::thread::sleep(Duration::from_millis(10));
                }
                Some(Err(e)) => {
                    break Err(format!("failed to accept connection: {e}"));
                }
            }
        };

        Ok(RuntimeValue::result(result))
    }
}

pub struct TcpRead;

impl NativeFunction for TcpRead {
    fn name(&self) -> String {
        String::from("net.tcp_read")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let len = resolve_int(env, pop_or_null(&mut args))?;
        let stream = resolve_host(env, pop_or_null(&mut args))?;

        let mut buf = vec![0u8; len.max(0).cast_unsigned()];

        let result = {
            let mut guard = stream.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

            let stream = guard
                .as_any_mut()
                .downcast_mut::<HostTcpStream>()
                .ok_or_else(|| RuntimeError::Io(String::from("Downcasted to wrong type")))?;

            stream
                .0
                .read(&mut buf)
                .map_err(|e| format!("failed to read from tcp stream: {e}"))
                .map(|n| {
                    buf.truncate(n);
                    let out = String::from_utf8_lossy(&buf).to_string();
                    RuntimeValue::Str(Ustr::from(&out))
                })
        };

        Ok(RuntimeValue::result(result))
    }
}

pub struct TcpReadLine;

impl NativeFunction for TcpReadLine {
    fn name(&self) -> String {
        String::from("net.tcp_read_line")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let stream = resolve_host(env, pop_or_null(&mut args))?;

        let result = {
            let mut guard = stream.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

            let stream = guard
                .as_any_mut()
                .downcast_mut::<HostTcpStream>()
                .ok_or_else(|| RuntimeError::Io(String::from("Downcasted to wrong type")))?;

            (|| -> Result<String, String> {
                let mut out = Vec::new();
                let mut byte = [0u8; 1];

                loop {
                    match stream.0.read(&mut byte) {
                        Ok(0) => break,
                        Ok(_) => {
                            out.push(byte[0]);
                            if byte[0] == b'\n' {
                                break;
                            }
                        }
                        Err(e)
                            if matches!(
                                e.kind(),
                                std::io::ErrorKind::WouldBlock | std::io::ErrorKind::TimedOut
                            ) =>
                        {
                            return Err(format!("failed to read from tcp stream: {e}"));
                        }
                        Err(e) => return Err(format!("failed to read from tcp stream: {e}")),
                    }
                }

                Ok(String::from_utf8_lossy(&out).to_string())
            })()
        };

        Ok(RuntimeValue::result(
            result.map(|text| RuntimeValue::Str(Ustr::from(&text))),
        ))
    }
}

pub struct TcpWrite;

impl NativeFunction for TcpWrite {
    fn name(&self) -> String {
        String::from("net.tcp_write")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let data = resolve_str(env, pop_or_null(&mut args))?;
        let stream = resolve_host(env, pop_or_null(&mut args))?;

        let result = {
            let mut guard = stream.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

            let stream = guard
                .as_any_mut()
                .downcast_mut::<HostTcpStream>()
                .ok_or_else(|| RuntimeError::Io(String::from("Downcasted to wrong type")))?;

            stream
                .0
                .write_all(data.as_bytes())
                .map_err(|e| format!("failed to write to tcp stream: {e}"))
                .map(|_| RuntimeValue::UInt(data.len()))
        };

        Ok(RuntimeValue::result(result))
    }
}

pub struct TcpClose;

impl NativeFunction for TcpClose {
    fn name(&self) -> String {
        String::from("net.tcp_close")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let stream = resolve_host(env, pop_or_null(&mut args))?;

        let result = {
            let mut guard = stream.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

            if let Some(stream) = guard.as_any_mut().downcast_mut::<HostTcpStream>() {
                match stream.0.shutdown(Shutdown::Both) {
                    Ok(()) => Ok(RuntimeValue::Null),
                    Err(e)
                        if matches!(
                            e.kind(),
                            std::io::ErrorKind::NotConnected | std::io::ErrorKind::BrokenPipe
                        ) =>
                    {
                        Ok(RuntimeValue::Null)
                    }
                    Err(e) => Err(format!("failed to close tcp stream: {e}")),
                }
            } else if let Some(listener) = guard.as_any_mut().downcast_mut::<HostTcpListener>() {
                listener.closed = true;
                listener.listener = None;
                Ok(RuntimeValue::Null)
            } else {
                Err("host value is not a tcp stream or listener".to_string())
            }
        };

        Ok(RuntimeValue::result(result))
    }
}

pub struct TcpSetTimeout;

impl NativeFunction for TcpSetTimeout {
    fn name(&self) -> String {
        String::from("net.tcp_set_timeout")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let timeout_ms = resolve_int(env, pop_or_null(&mut args))?;
        let stream = resolve_host(env, pop_or_null(&mut args))?;

        let result = {
            let mut guard = stream.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

            let stream = guard
                .as_any_mut()
                .downcast_mut::<HostTcpStream>()
                .ok_or_else(|| RuntimeError::Io(String::from("Downcasted to wrong type")))?;

            let timeout = if timeout_ms < 0 {
                None
            } else {
                Some(Duration::from_millis(timeout_ms as u64))
            };

            stream
                .0
                .set_timeout(timeout)
                .map_err(|e| format!("failed to set tcp timeout: {e}"))
                .map(|_| RuntimeValue::Null)
        };

        Ok(RuntimeValue::result(result))
    }
}

pub struct TcpConnectTimeout;

impl NativeFunction for TcpConnectTimeout {
    fn name(&self) -> String {
        String::from("net.tcp_connect_timeout")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[3])?;

        let timeout_ms = resolve_int(env, pop_or_null(&mut args))?;
        let port = resolve_int(env, pop_or_null(&mut args))?;
        let host = resolve_str(env, pop_or_null(&mut args))?.to_string();

        let port = {
            let key = key_for(host.as_str(), port);
            port_redirects()
                .lock()
                .ok()
                .and_then(|x| x.get(&key).copied())
                .unwrap_or(port)
        };

        let addr = format!("{}:{}", host, port);
        let timeout = Duration::from_millis(timeout_ms as u64);

        let result = (|| -> Result<RuntimeValue, String> {
            let mut last_err = String::from("no address resolved");
            let mut resolved = false;

            for socket_addr in addr
                .to_socket_addrs()
                .map_err(|e| format!("failed to resolve {addr}: {e}"))?
            {
                resolved = true;

                match TcpStream::connect_timeout(&socket_addr, timeout) {
                    Ok(stream) => {
                        stream
                            .set_nonblocking(false)
                            .map_err(|e| format!("failed to configure tcp stream {addr}: {e}"))?;

                        return Ok(RuntimeValue::Host(Arc::new(Mutex::new(
                            HostTcpStream::from(stream),
                        ))));
                    }
                    Err(e) => last_err = format!("failed to connect to {addr}: {e}"),
                }
            }

            if !resolved {
                return Err(format!("failed to resolve {addr}"));
            }

            Err(last_err)
        })();

        Ok(RuntimeValue::result(result))
    }
}

pub struct TcpWriteBytes;

impl NativeFunction for TcpWriteBytes {
    fn name(&self) -> String {
        String::from("net.tcp_write_bytes")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let data = resolve_list(env, pop_or_null(&mut args))?;
        let stream = resolve_host(env, pop_or_null(&mut args))?;

        let bytes = match data.get_bytes() {
            Ok(b) => b,
            Err(e) => return Ok(RuntimeValue::result(Err(e))),
        };

        let result = {
            let mut guard = stream.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

            let stream = guard
                .as_any_mut()
                .downcast_mut::<HostTcpStream>()
                .ok_or_else(|| RuntimeError::Io(String::from("Downcasted to wrong type")))?;

            stream
                .0
                .write_all(&bytes)
                .map_err(|e| format!("failed to write to tcp stream: {e}"))
                .map(|_| RuntimeValue::UInt(bytes.len()))
        };

        Ok(RuntimeValue::result(result))
    }
}

pub struct TcpReadBytes;

impl NativeFunction for TcpReadBytes {
    fn name(&self) -> String {
        String::from("net.tcp_read_bytes")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let len = resolve_int(env, pop_or_null(&mut args))?;
        let stream = resolve_host(env, pop_or_null(&mut args))?;

        let mut buf = vec![0u8; len.max(0).cast_unsigned()];

        let result = {
            let mut guard = stream.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;

            let stream = guard
                .as_any_mut()
                .downcast_mut::<HostTcpStream>()
                .ok_or_else(|| RuntimeError::Io(String::from("Downcasted to wrong type")))?;

            stream
                .0
                .read(&mut buf)
                .map_err(|e| format!("failed to read from tcp stream: {e}"))
                .map(|n| {
                    buf.truncate(n);
                    RuntimeValue::List(GcVec::new(
                        buf.iter().map(|b| RuntimeValue::Byte(*b)).collect(),
                    ))
                })
        };

        Ok(RuntimeValue::result(result))
    }
}
