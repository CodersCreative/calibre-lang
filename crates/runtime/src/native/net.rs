use crate::values::{Value, aggregate::GcAggregate, host::GcHost, string::GcString};
use std::collections::HashMap;
use std::hash::{Hash, Hasher};
use std::io::{Read, Write};
use std::net::{Shutdown, TcpListener, TcpStream, ToSocketAddrs};
use std::sync::OnceLock;
use std::time::Duration;
use wasm_sync::Mutex;

fn port_redirects() -> &'static Mutex<HashMap<String, isize>> {
    static REDIRECTS: OnceLock<Mutex<HashMap<String, isize>>> = OnceLock::new();
    REDIRECTS.get_or_init(|| Mutex::new(HashMap::new()))
}

fn key_for(host: &str, port: isize) -> String {
    format!("{host}:{port}")
}

#[derive(Debug)]
pub struct HostTcpStream(pub Mutex<TcpStream>);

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
pub struct HostTcpListener(pub TcpListener);

impl Hash for HostTcpListener {
    fn hash<H: Hasher>(&self, state: &mut H) {
        if let Ok(addr) = self.0.local_addr() {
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
                data: Box::new(HostTcpStream(Mutex::new(stream))),
            }
            .alloc(),
        )
        .ok(),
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
                data: Box::new(HostTcpListener(listener)),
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

    let result = (|| -> Result<TcpStream, String> {
        let (stream, _) = listener
            .0
            .accept()
            .map_err(|e| format!("failed to accept connection: {e}"))?;

        Ok(stream)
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
    let Some(stream) = downcast_stream(stream) else {
        return Value::string("invalid tcp stream").err();
    };

    let result = (|| -> Result<(), String> {
        let guard = stream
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
    })();

    match result {
        Ok(()) => Value::Null.ok(),
        Err(e) => Value::string(e).err(),
    }
}

fn parse_http_args(
    method: *mut GcString,
    url: *mut GcString,
    body: *mut GcString,
) -> Option<(String, String, String)> {
    Some((
        host_str(method)?,
        host_str(url)?,
        host_str(body).unwrap_or_default(),
    ))
}

fn send_http_request(
    method: &str,
    url: &str,
    body: &str,
    headers: &str,
) -> Result<(u16, Vec<String>, String), String> {
    let config = ureq::Agent::config_builder()
        .http_status_as_error(false)
        .timeout_global(Some(Duration::from_secs(30)))
        .build();

    let agent = ureq::Agent::new_with_config(config);

    let mut builder = ureq::http::Request::builder().method(method).uri(url);

    for line in headers.lines() {
        let line = line.trim();
        if line.is_empty() {
            continue;
        }

        let (name, value) = line
            .split_once(':')
            .ok_or_else(|| format!("invalid header line: {line}"))?;

        builder = builder.header(name.trim(), value.trim());
    }

    let request = builder.body(body.to_string()).map_err(|e| e.to_string())?;

    let mut resp = agent.run(request).map_err(|e| e.to_string())?;

    let status = resp.status().as_u16();

    let headers = resp
        .headers()
        .iter()
        .map(|(name, value)| format!("{name}: {}", value.to_str().unwrap_or("")))
        .collect();

    let body = resp
        .body_mut()
        .read_to_string()
        .map_err(|e| e.to_string())?;

    Ok((status, headers, body))
}

fn http_response_ok(parts: (u16, Vec<String>, String)) -> *mut GcAggregate {
    let (status, headers, body) = parts;

    Value::Tuple(
        GcAggregate::new(vec![
            Value::UInt(status as u64),
            Value::list(headers.into_iter().map(Value::string).collect()),
            Value::string(body),
        ])
        .alloc(),
    )
    .ok()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_http_request(
    method: *mut GcString,
    url: *mut GcString,
    body: *mut GcString,
) -> *mut GcAggregate {
    let Some((method, url, body)) = parse_http_args(method, url, body) else {
        return Value::string("invalid http_request arguments").err();
    };

    match send_http_request(&method, &url, &body, "") {
        Ok(parts) => http_response_ok(parts),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_net_http_request_headers(
    method: *mut GcString,
    url: *mut GcString,
    body: *mut GcString,
    headers: *mut GcString,
) -> *mut GcAggregate {
    let (Some(method), Some(url)) = (host_str(method), host_str(url)) else {
        return Value::string("invalid http_request_headers arguments").err();
    };

    let body = host_str(body).unwrap_or_default();
    let headers = host_str(headers).unwrap_or_default();

    match send_http_request(&method, &url, &body, &headers) {
        Ok(parts) => http_response_ok(parts),
        Err(e) => Value::string(e).err(),
    }
}
