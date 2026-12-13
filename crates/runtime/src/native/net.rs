use crate::values::list::GcList;
use crate::values::{Value, aggregate::GcAggregate, host::GcHost, string::GcString};
use rustls::pki_types::pem::PemObject;
use rustls::pki_types::{CertificateDer, PrivateKeyDer, ServerName};
use rustls::server::ServerConfig;
use rustls::{ClientConfig, ClientConnection, RootCertStore, ServerConnection, StreamOwned};
use std::collections::HashMap;
use std::fmt::Debug;
use std::hash::{Hash, Hasher};
use std::io::{Read, Write};
use std::net::{Shutdown, SocketAddr, TcpListener, TcpStream, ToSocketAddrs};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, OnceLock};
use std::time::Duration;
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
pub struct HostTcpStream(pub Mutex<HostStream>);

impl Hash for HostTcpStream {
    fn hash<H: Hasher>(&self, state: &mut H) {
        if let Ok(stream) = self.0.lock()
            && let Ok(addr) = stream.local_addr()
        {
            addr.hash(state);
        }

        if let Ok(stream) = self.0.lock()
            && let Ok(addr) = stream.peer_addr()
        {
            addr.hash(state);
        }
    }
}

#[derive(Debug)]
pub struct HostTcpListener {
    pub listener: Mutex<Option<TcpListener>>,
    pub closed: AtomicBool,
}

impl Hash for HostTcpListener {
    fn hash<H: Hasher>(&self, state: &mut H) {
        if let Ok(listener) = self.listener.lock()
            && let Some(listener) = listener.as_ref()
            && let Ok(addr) = listener.local_addr()
        {
            addr.hash(state);
        }
    }
}

fn host_str(ptr: *mut GcString) -> Option<String> {
    if ptr.is_null() {
        return None;
    }

    Some(unsafe { (*ptr).data.clone() })
}

fn downcast_stream(host: *mut GcHost) -> Option<&'static mut HostTcpStream> {
    GcHost::downcast_mut::<HostTcpStream>(host)
}

fn downcast_listener(host: *mut GcHost) -> Option<&'static mut HostTcpListener> {
    GcHost::downcast_mut::<HostTcpListener>(host)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_connect(host: *mut GcString, port: i64) -> *mut GcAggregate {
    let (Some(host), true) = (host_str(host), port >= 0) else {
        return Value::string("invalid tcp_connect arguments").err();
    };

    let port = port as isize;

    let remapped_port = {
        let key = key_for(host.as_str(), port);
        port_redirects()
            .lock()
            .ok()
            .and_then(|x| x.get(&key).copied())
            .unwrap_or(port)
    };

    let addr = format!("{host}:{remapped_port}");

    let result = (|| -> Result<TcpStream, String> {
        let stream = TcpStream::connect(addr.as_str())
            .map_err(|e| format!("failed to connect to {addr}: {e}"))?;

        stream
            .set_nonblocking(false)
            .map_err(|e| format!("failed to configure tcp stream {addr}: {e}"))?;

        Ok(stream)
    })();

    match result {
        Ok(stream) => Value::Host(
            GcHost {
                data: Box::new(HostTcpStream(Mutex::new(HostStream::Tcp(stream)))),
            }
            .alloc(),
        )
        .ok(),
        Err(e) => Value::string(e).err(),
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
    port: i64,
    timeout: Option<Duration>,
) -> Result<HostStream, String> {
    let port = port as isize;

    let port = {
        let key = key_for(host, port);
        port_redirects()
            .lock()
            .ok()
            .and_then(|x| x.get(&key).copied())
            .unwrap_or(port)
    };

    let addr = format!("{host}:{port}");

    let mut tcp = match timeout {
        Some(timeout) => {
            let mut last_err = String::from("no address resolved");
            let mut resolved = false;
            let mut stream = None;

            for socket_addr in addr
                .to_socket_addrs()
                .map_err(|e| format!("failed to resolve {addr}: {e}"))?
            {
                resolved = true;

                match TcpStream::connect_timeout(&socket_addr, timeout) {
                    Ok(s) => {
                        stream = Some(s);
                        break;
                    }
                    Err(e) => last_err = format!("failed to connect to {addr}: {e}"),
                }
            }

            match stream {
                Some(stream) => stream,
                _ => {
                    if !resolved {
                        return Err(format!("failed to resolve {addr}"));
                    }

                    return Err(last_err);
                }
            }
        }
        _ => TcpStream::connect(addr.as_str())
            .map_err(|e| format!("failed to connect to {addr}: {e}"))?,
    };

    tcp.set_nonblocking(false)
        .map_err(|e| format!("failed to configure tcp stream {addr}: {e}"))?;

    let config = tls_config()?;

    let server_name = ServerName::try_from(host.to_string())
        .map_err(|e| format!("invalid tls server name '{host}': {e}"))?;

    let mut conn = ClientConnection::new(config, server_name)
        .map_err(|e| format!("failed to create tls connection to {addr}: {e}"))?;

    conn.complete_io(&mut tcp)
        .map_err(|e| format!("tls handshake with {addr} failed: {e}"))?;

    Ok(HostStream::Tls(Box::new(StreamOwned::new(conn, tcp))))
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tls_connect(host: *mut GcString, port: i64) -> *mut GcAggregate {
    let (Some(host), true) = (host_str(host), port >= 0) else {
        return Value::string("invalid tls_connect arguments").err();
    };

    match tls_connect_inner(&host, port, None) {
        Ok(stream) => Value::Host(
            GcHost {
                data: Box::new(HostTcpStream(Mutex::new(stream))),
            }
            .alloc(),
        )
        .ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tls_connect_timeout(
    host: *mut GcString,
    port: i64,
    timeout_ms: i64,
) -> *mut GcAggregate {
    let (Some(host), true) = (host_str(host), port >= 0) else {
        return Value::string("invalid tls_connect_timeout arguments").err();
    };

    match tls_connect_inner(
        &host,
        port,
        Some(Duration::from_millis(timeout_ms.max(0) as u64)),
    ) {
        Ok(stream) => Value::Host(
            GcHost {
                data: Box::new(HostTcpStream(Mutex::new(stream))),
            }
            .alloc(),
        )
        .ok(),
        Err(e) => Value::string(e).err(),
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

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tls_accept(
    stream: *mut GcHost,
    cert: *mut GcString,
    key: *mut GcString,
) -> *mut GcAggregate {
    let (Some(stream), Some(cert), Some(key)) =
        (downcast_stream(stream), host_str(cert), host_str(key))
    else {
        return Value::string("invalid tls_accept arguments").err();
    };

    let result = (|| -> Result<(), String> {
        let mut guard = stream
            .0
            .lock()
            .map_err(|e| format!("failed to lock tcp stream: {e}"))?;

            let config = tls_server_config(&cert, &key)?;

            let old = std::mem::replace(&mut *guard, HostStream::Empty);

            let mut tcp = match old {
                HostStream::Tcp(tcp) => tcp,
                other => {
                    *guard = other;
                    return Err("tls_accept requires a plain tcp stream".to_string());
                }
            };

            let mut conn = ServerConnection::new(config)
                .map_err(|e| format!("failed to create tls server connection: {e}"))?;

            match conn.complete_io(&mut tcp) {
                Ok(_) => {
                    *guard = HostStream::TlsServer(Box::new(StreamOwned::new(conn, tcp)));
                    Ok(())
                }
                Err(e) => {
                    *guard = HostStream::Tcp(tcp);
                    Err(format!("tls handshake failed: {e}"))
                }
            }
    })();

    match result {
        Ok(()) => Value::Null.ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_listen(host: *mut GcString, port: i64) -> *mut GcAggregate {
    let (Some(host), true) = (host_str(host), port >= 0) else {
        return Value::string("invalid tcp_listen arguments").err();
    };

    let port = port as isize;
    let addr = format!("{host}:{port}");

    let result = (|| -> Result<TcpListener, String> {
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
                let fallback_addr = format!("{host}:0");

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

        Ok(listener)
    })();

    match result {
        Ok(listener) => Value::Host(
            GcHost {
                data: Box::new(HostTcpListener {
                    listener: Mutex::new(Some(listener)),
                    closed: AtomicBool::new(false),
                }),
            }
            .alloc(),
        )
        .ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_accept(listener: *mut GcHost) -> *mut GcAggregate {
    let Some(listener) = downcast_listener(listener) else {
        return Value::string("invalid tcp listener").err();
    };

    let result = loop {
        if listener.closed.load(Ordering::Relaxed) {
            break Err("tcp listener is closed".to_string());
        }

        let attempt = match listener.listener.lock() {
            Ok(guard) => guard.as_ref().map(|l| l.accept()),
            Err(e) => break Err(format!("failed to lock tcp listener: {e}")),
        };

        match attempt {
            None => break Err("tcp listener is closed".to_string()),
            Some(Ok((stream, _))) => {
                break Ok(stream);
            }
            Some(Err(e)) if e.kind() == std::io::ErrorKind::WouldBlock => {
                std::thread::sleep(Duration::from_millis(10));
            }
            Some(Err(e)) => {
                break Err(format!("failed to accept connection: {e}"));
            }
        }
    };

    match result {
        Ok(stream) => Value::Host(
            GcHost {
                data: Box::new(HostTcpStream(Mutex::new(HostStream::Tcp(stream)))),
            }
            .alloc(),
        )
        .ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_read(stream: *mut GcHost, len: i64) -> *mut GcAggregate {
    let Some(stream) = downcast_stream(stream) else {
        return Value::string("invalid tcp stream").err();
    };

    let mut buf = vec![0u8; len.max(0) as usize];

    let result = (|| -> Result<String, String> {
        let mut guard = stream
            .0
            .lock()
            .map_err(|e| format!("failed to lock tcp stream: {e}"))?;

        let n = guard
            .read(&mut buf)
            .map_err(|e| format!("failed to read from tcp stream: {e}"))?;

        buf.truncate(n);
        Ok(String::from_utf8_lossy(&buf).to_string())
    })();

    match result {
        Ok(text) => Value::string(text).ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_read_line(stream: *mut GcHost) -> *mut GcAggregate {
    let Some(stream) = downcast_stream(stream) else {
        return Value::string("invalid tcp stream").err();
    };

    let result = (|| -> Result<String, String> {
        let mut guard = stream
            .0
            .lock()
            .map_err(|e| format!("failed to lock tcp stream: {e}"))?;

        let mut out = Vec::new();
        let mut byte = [0u8; 1];

        loop {
            match guard.read(&mut byte) {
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
    })();

    match result {
        Ok(text) => Value::string(text).ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_read_exact(stream: *mut GcHost, len: i64) -> *mut GcAggregate {
    let Some(stream) = downcast_stream(stream) else {
        return Value::string("invalid tcp stream").err();
    };

    let mut buf = vec![0u8; len.max(0) as usize];

    let result = (|| -> Result<String, String> {
        let mut guard = stream
            .0
            .lock()
            .map_err(|e| format!("failed to lock tcp stream: {e}"))?;

        let mut filled = 0usize;

        while filled < buf.len() {
            match guard.read(&mut buf[filled..]) {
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
    })();

    match result {
        Ok(text) => Value::string(text).ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_write(
    stream: *mut GcHost,
    data: *mut GcString,
) -> *mut GcAggregate {
    let (Some(stream), Some(data)) = (downcast_stream(stream), host_str(data)) else {
        return Value::string("invalid tcp_write arguments").err();
    };

    let result = (|| -> Result<usize, String> {
        let mut guard = stream
            .0
            .lock()
            .map_err(|e| format!("failed to lock tcp stream: {e}"))?;

        guard
            .write_all(data.as_bytes())
            .map_err(|e| format!("failed to write to tcp stream: {e}"))
            .map(|_| data.len())
    })();

    match result {
        Ok(n) => Value::UInt(n as u64).ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_close(stream: *mut GcHost) -> *mut GcAggregate {
    let result = (|| -> Result<(), String> {
        if let Some(stream) = GcHost::downcast_mut::<HostTcpStream>(stream) {
            let mut guard = stream
                .0
                .lock()
                .map_err(|e| format!("failed to lock tcp stream: {e}"))?;

            match guard.shutdown(Shutdown::Both) {
                Ok(()) => Ok(()),
                Err(e)
                    if matches!(
                        e.kind(),
                        std::io::ErrorKind::NotConnected | std::io::ErrorKind::BrokenPipe
                    ) =>
                {
                    Ok(())
                }
                Err(e) => Err(format!("failed to close tcp stream: {e}")),
            }
        } else if let Some(listener) = GcHost::downcast_mut::<HostTcpListener>(stream) {
            listener.closed.store(true, Ordering::Relaxed);

            if let Ok(mut guard) = listener.listener.lock() {
                *guard = None;
            }

            Ok(())
        } else {
            Err("host value is not a tcp stream or listener".to_string())
        }
    })();

    match result {
        Ok(()) => Value::Null.ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_set_timeout(
    stream: *mut GcHost,
    timeout_ms: i64,
) -> *mut GcAggregate {
    let Some(stream) = downcast_stream(stream) else {
        return Value::string("invalid tcp stream").err();
    };

    let result = (|| -> Result<(), String> {
        let mut guard = stream
            .0
            .lock()
            .map_err(|e| format!("failed to lock tcp stream: {e}"))?;

        let timeout = if timeout_ms < 0 {
            None
        } else {
            Some(Duration::from_millis(timeout_ms as u64))
        };

        guard
            .set_timeout(timeout)
            .map_err(|e| format!("failed to set tcp timeout: {e}"))
    })();

    match result {
        Ok(()) => Value::Null.ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_connect_timeout(
    host: *mut GcString,
    port: i64,
    timeout_ms: i64,
) -> *mut GcAggregate {
    let (Some(host), true) = (host_str(host), port >= 0) else {
        return Value::string("invalid tcp_connect_timeout arguments").err();
    };

    let port = port as isize;

    let port = {
        let key = key_for(host.as_str(), port);
        port_redirects()
            .lock()
            .ok()
            .and_then(|x| x.get(&key).copied())
            .unwrap_or(port)
    };

    let addr = format!("{host}:{port}");
    let timeout = Duration::from_millis(timeout_ms.max(0) as u64);

    let result = (|| -> Result<HostStream, String> {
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

                    return Ok(HostStream::Tcp(stream));
                }
                Err(e) => last_err = format!("failed to connect to {addr}: {e}"),
            }
        }

        if !resolved {
            return Err(format!("failed to resolve {addr}"));
        }

        Err(last_err)
    })();

    match result {
        Ok(stream) => Value::Host(
            GcHost {
                data: Box::new(HostTcpStream(Mutex::new(stream))),
            }
            .alloc(),
        )
        .ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_write_bytes(
    stream: *mut GcHost,
    data: *mut GcList,
) -> *mut GcAggregate {
    let Some(stream) = downcast_stream(stream) else {
        return Value::string("invalid tcp stream").err();
    };

    let result = unsafe { (*data).get_bytes() }.and_then(|bytes| {
        let mut guard = stream
            .0
            .lock()
            .map_err(|e| format!("failed to lock tcp stream: {e}"))?;

        guard
            .write_all(&bytes)
            .map_err(|e| format!("failed to write to tcp stream: {e}"))
            .map(|_| bytes.len())
    });

    match result {
        Ok(n) => Value::UInt(n as u64).ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_tcp_read_bytes(stream: *mut GcHost, len: i64) -> *mut GcAggregate {
    let Some(stream) = downcast_stream(stream) else {
        return Value::string("invalid tcp stream").err();
    };

    let mut buf = vec![0u8; len.max(0) as usize];

    let result = (|| -> Result<usize, String> {
        let mut guard = stream
            .0
            .lock()
            .map_err(|e| format!("failed to lock tcp stream: {e}"))?;

        guard
            .read(&mut buf)
            .map_err(|e| format!("failed to read from tcp stream: {e}"))
    })();

    match result {
        Ok(n) => {
            buf.truncate(n);
            Value::List(
                GcList {
                    data: buf.into_iter().map(Value::Byte).collect(),
                }
                .alloc(),
            )
            .ok()
        }
        Err(e) => Value::string(e).err(),
    }
}
