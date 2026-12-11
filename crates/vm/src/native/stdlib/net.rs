use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, pop_or_null, resolve_host, resolve_int, resolve_str},
    },
    value::{GcMap, GcVec, RuntimeValue, ValueSlot},
};
use calibre_parser::ast::ObjectMap;
use std::net::{Shutdown, TcpListener, TcpStream, ToSocketAddrs};
use std::sync::{Arc, OnceLock};
use std::{collections::HashMap, time::Duration};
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

#[derive(Debug)]
pub struct HostTcpStream(pub TcpStream);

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
        Self(value)
    }
}

#[derive(Debug)]
pub struct HostTcpListener(pub TcpListener);

impl Hash for HostTcpListener {
    fn hash<H: Hasher>(&self, state: &mut H) {
        if let Ok(x) = self.0.local_addr() {
            x.hash(state)
        }
    }
}

impl From<TcpListener> for HostTcpListener {
    fn from(value: TcpListener) -> Self {
        Self(value)
    }
}

pub struct HttpRequest;

fn parse_http_args(
    env: &VM,
    mut args: Vec<RuntimeValue>,
) -> Result<(String, String, String), RuntimeError> {
    expect_num_args(&args, &[3])?;

    let parts = [
        resolve_str(env, pop_or_null(&mut args))?,
        resolve_str(env, pop_or_null(&mut args))?,
        resolve_str(env, pop_or_null(&mut args))?,
    ];

    let parts = [parts[0].as_str(), parts[1].as_str(), parts[2].as_str()];

    let looks_like_method = |s: &str| {
        matches!(
            s.trim(),
            "GET" | "POST" | "PUT" | "PATCH" | "DELETE" | "HEAD" | "OPTIONS" | "TRACE"
        )
    };

    let looks_like_url = |s: &str| s.contains("://") || s.starts_with("http");

    let mut method_idx = None;
    let mut url_idx = None;

    for (idx, part) in parts.iter().enumerate().rev() {
        if method_idx.is_none() && looks_like_method(part) {
            method_idx = Some(idx);
        }

        if url_idx.is_none() && looks_like_url(part) {
            url_idx = Some(idx);
        }
    }

    let method_idx = method_idx.unwrap_or(2);
    let url_idx = url_idx.unwrap_or(if method_idx == 2 { 1 } else { 2 });
    let body_idx = (0..3)
        .find(|idx| *idx != method_idx && *idx != url_idx)
        .unwrap_or(0);

    let method = parts[method_idx].to_string();
    let url = parts[url_idx].to_string();
    let body = parts[body_idx].to_string();

    Ok((method, url, body))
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

fn http_response_value(parts: (u16, Vec<String>, String)) -> RuntimeValue {
    let (status, headers, body) = parts;

    RuntimeValue::Aggregate(
        None,
        Arc::new(GcMap(ObjectMap(vec![
            (
                Ustr::from("0"),
                ValueSlot::new(RuntimeValue::UInt(status as usize)),
            ),
            (
                Ustr::from("1"),
                ValueSlot::new(RuntimeValue::List(GcVec::new(
                    headers
                        .into_iter()
                        .map(|h| RuntimeValue::Str(Ustr::from(&h)))
                        .collect(),
                ))),
            ),
            (
                Ustr::from("2"),
                ValueSlot::new(RuntimeValue::Str(Ustr::from(&body))),
            ),
        ]))),
    )
}

impl NativeFunction for HttpRequest {
    fn name(&self) -> String {
        String::from("net.http_request")
    }

    fn run(&self, env: &mut VM, args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        let (method, url, body) = parse_http_args(env, args)?;
        Ok(RuntimeValue::result(
            send_http_request(&method, &url, &body, "").map(http_response_value),
        ))
    }
}

pub struct HttpRequestHeaders;

impl NativeFunction for HttpRequestHeaders {
    fn name(&self) -> String {
        String::from("net.http_request_headers")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[4])?;

        let headers = resolve_str(env, pop_or_null(&mut args))?;
        let body = resolve_str(env, pop_or_null(&mut args))?;
        let url = resolve_str(env, pop_or_null(&mut args))?;
        let method = resolve_str(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::result(
            send_http_request(
                method.as_str(),
                url.as_str(),
                body.as_str(),
                headers.as_str(),
            )
            .map(http_response_value),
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

        let result = {
            let mut guard = listener
                .lock()
                .map_err(|e| RuntimeError::Io(e.to_string()))?;

            let listener = guard
                .as_any_mut()
                .downcast_mut::<HostTcpListener>()
                .ok_or_else(|| RuntimeError::Io(String::from("Downcasted to wrong type")))?;

            (|| -> Result<RuntimeValue, String> {
                let (stream, _) = listener
                    .0
                    .accept()
                    .map_err(|e| format!("failed to accept connection: {e}"))?;

                Ok(RuntimeValue::Host(Arc::new(Mutex::new(
                    HostTcpStream::from(stream),
                ))))
            })()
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

            let stream = guard
                .as_any_mut()
                .downcast_mut::<HostTcpStream>()
                .ok_or_else(|| RuntimeError::Io(String::from("Downcasted to wrong type")))?;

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
        };

        Ok(RuntimeValue::result(result))
    }
}
