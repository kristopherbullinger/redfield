use std::io::{Error as IoError, Read, Write};

pub type Result<T> = std::result::Result<T, Error>;
#[derive(Debug)]
pub struct Error(ErrorKind);

const MAX_MSG_LEN: u16 = u16::MAX >> 4;

#[derive(strum_macros::FromRepr, Debug, Clone, Copy)]
#[repr(u8)]
pub enum WireType {
    /// Types that are one byte long: `u8`, `i8`, and `bool`.
    OneByte = 0,
    /// Types that are two bytes long: `u16` and `i16`.
    TwoByte = 1,
    /// Types that are four bytes long: `u32`, `i32` and `f32`.
    FourByte = 2,
    /// Types that are eight bytes long: `u64`, `i64`, and `f64`.
    EightByte = 3,
    /// Bytes or Strings that whose length fits in a `u8`.
    BytesShort = 4,
    /// Bytes or Strings that whose length fits in a `u16`.
    BytesMedium = 5,
    /// Bytes or Strings that whose length fits in a `u32`.
    BytesLong = 6,
    /// Lists whose length fits in a `u8`.
    ListShort = 7,
    /// Lists whose length fits in a `u16`.
    ListMedium = 8,
    /// Lists whose length fits in a `u32`.
    ListLong = 9,
    /// Messages with an amonut of fields that fits in a `u8`.
    MessageShort = 10,
    /// Messages with an amonut of fields that fits in a `u16`.
    MessageLong = 11,
    /// One tag-value pair.
    OneOf = 12,
    /// Null.
    Null = 13,
}

pub const WIRE_TYPE_MASK: u8 = 0b1111;
pub const WIRE_TYPE_BITS: u8 = 4;

#[derive(Debug)]
pub struct FieldNumber(pub u16);

impl WireType {
    fn from_byte(b: u8) -> Result<WireType> {
        WireType::from_repr(b).ok_or(Error(ErrorKind::InvalidWireType(b)))
    }
}

pub fn read_tag<R: Read>(mut r: R) -> Result<(FieldNumber, WireType)> {
    let mut buf = [0u8; 2];
    r.read_exact(&mut buf)
        .map_err(|io| Error(ErrorKind::Io(io)))?;
    let tag = u16::from_le_bytes(buf);
    let field_number = tag >> WIRE_TYPE_BITS;
    let wt = tag as u8 & WIRE_TYPE_MASK;
    let wt = WireType::from_byte(wt)?;
    Ok((FieldNumber(field_number), wt))
}

pub fn write_tag<W: Write>(w: W, field_number: u16, wire_type: WireType) -> Result<()> {
    let tag: u16 = field_number << WIRE_TYPE_BITS & (wire_type as u8 as u16);
    write_u16(w, tag)?;
    Ok(())
}

pub fn write_list_tag_and_length<W: Write>(mut w: W, field_number: u16, len: usize) -> Result<()> {
    let len: u32 = len.try_into().map_err(|_| Error(ErrorKind::ListTooLong))?;
    if len <= u8::MAX as u32 {
        let len = len as u8;
        let wt = WireType::ListShort;
        write_tag(&mut w, field_number, wt)?;
        write_u8(&mut w, len)
    } else if len <= u16::MAX as u32 {
        let wt = WireType::ListMedium;
        write_tag(&mut w, field_number, wt)?;
        write_u16(w, len as u16)
    } else {
        let wt = WireType::ListLong;
        write_tag(&mut w, field_number, wt)?;
        write_u32(w, len)
    }
}

pub fn write_list_with_tag_and_length<W: Write, S: AsRef<[E]>, E: Encode>(
    mut w: W,
    field_number: u16,
    s: S,
) -> Result<()> {
    let s = s.as_ref();
    let len: u32 = s
        .len()
        .try_into()
        .map_err(|_| Error(ErrorKind::ListTooLong))?;
    if len <= u8::MAX as u32 {
        let len = len as u8;
        let wt = WireType::ListShort;
        write_tag(&mut w, field_number, wt)?;
        write_u8(&mut w, len)?;
    } else if len <= u16::MAX as u32 {
        let wt = WireType::ListMedium;
        write_tag(&mut w, field_number, wt)?;
        write_u16(&mut w, len as u16)?;
    } else {
        let wt = WireType::ListLong;
        write_tag(&mut w, field_number, wt)?;
        write_u32(&mut w, len)?;
    }
    for item in s.iter() {
        Encode::encode(item, &mut w)?;
    }
    Ok(())
}

pub fn write_bytes_with_tag_and_length<S: AsRef<[u8]>, W: Write>(
    mut w: W,
    field_number: u16,
    s: S,
) -> Result<()> {
    let s = s.as_ref();
    let len: u32 = s
        .len()
        .try_into()
        .map_err(|_| Error(ErrorKind::ListTooLong))?;
    if len <= u8::MAX as u32 {
        let len = len as u8;
        let wt = WireType::BytesShort;
        write_tag(&mut w, field_number, wt)?;
        write_u8(&mut w, len)?;
    } else if len <= u16::MAX as u32 {
        let wt = WireType::BytesMedium;
        write_tag(&mut w, field_number, wt)?;
        write_u16(&mut w, len as u16)?;
    } else {
        let wt = WireType::BytesLong;
        write_tag(&mut w, field_number, wt)?;
        write_u32(&mut w, len)?;
    }
    write_bytes(s, &mut w)?;
    Ok(())
}

pub fn write_bool<W: Write>(mut w: W, b: bool) -> Result<()> {
    match w.write(&[b as u8]) {
        Ok(_) => Ok(()),
        Err(io) => Err(Error(ErrorKind::Io(io))),
    }
}

pub fn read_bool<R: Read>(mut r: R) -> Result<bool> {
    let mut buf = [0u8; 1];
    match r.read_exact(&mut buf) {
        Ok(_) => match buf[0] {
            0 => Ok(false),
            1 => Ok(true),
            _ => Err(Error(ErrorKind::InvalidBool(buf[0]))),
        },
        Err(io) => Err(Error(ErrorKind::Io(io))),
    }
}

macro_rules! read_write_as_le {
    ($($ty:ty),* $(,)?) => {
        paste::paste! {
            $(
                pub fn [<write_ $ty>]<W: Write>(mut w: W, n: $ty) -> Result<()> {
                    let b = $ty::to_le_bytes(n);
                    w.write_all(&b).map_err(|e| Error(ErrorKind::Io(e)))?;
                    Ok(())
                }
                pub fn [<read_ $ty>]<R: std::io::Read>(mut r: R) -> Result<$ty> {
                    let mut buf = [0u8; std::mem::size_of::<$ty>()];
                    r.read_exact(&mut buf).map_err(|e| Error(ErrorKind::Io(e)))?;
                    Ok($ty::from_le_bytes(buf))
                }
            )*
        }
    };
}

read_write_as_le!(u8, i8, u16, i16, u32, i32, f32, u64, i64, f64);

pub fn read_string<R: Read>(r: R, mut buf: Vec<u8>, len: u64) -> Result<String> {
    buf.clear();
    read_n(r, &mut buf, len)?;
    let s = String::from_utf8(buf).map_err(|_| Error(ErrorKind::InvalidUtf8))?;
    Ok(s)
}

pub fn write_bytes<S: AsRef<[u8]>, W: Write>(s: S, mut w: W) -> Result<()> {
    let s = s.as_ref();
    w.write_all(s).map_err(|e| Error(ErrorKind::Io(e)))?;
    Ok(())
}

pub fn read_n<R: Read, W: Write>(r: R, mut w: W, len: u64) -> Result<()> {
    let mut reader = r.take(len);
    std::io::copy(&mut reader, &mut w).map_err(|io| Error(ErrorKind::Io(io)))?;
    Ok(())
}

pub fn write_message_tag<W: Write>(w: W, field_number: u16, len: u16) -> Result<()> {
    if len <= u8::MAX as u16 {
        write_tag(w, field_number, WireType::MessageShort)?;
    } else if len <= MAX_MSG_LEN {
        write_tag(w, field_number, WireType::MessageLong)?;
    } else {
        return Err(Error(ErrorKind::TooManyMessageFields));
    }
    Ok(())
}

pub fn write_message_len<W: Write>(w: W, len: u16) -> Result<()> {
    if len <= u8::MAX as u16 {
        let len = len as u8;
        write_u8(w, len)?;
    } else if len <= MAX_MSG_LEN {
        write_u16(w, len)?;
    } else {
        return Err(Error(ErrorKind::TooManyMessageFields));
    }
    Ok(())
}

#[derive(Debug)]
pub enum ErrorKind {
    WrongWireType(WireType),
    InvalidWireType(u8),
    InvalidBool(u8),
    NotEnoughBytes,
    TooManyBytes,
    InvalidUtf8,
    TooManyMessageFields,
    ListTooLong,
    Io(IoError),
}

impl std::error::Error for Error {}
impl std::fmt::Display for Error {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self.0 {
            ErrorKind::WrongWireType(t) => write!(f, "unexpected wire type: got {:?}", t)?,
            ErrorKind::InvalidWireType(b) => write!(f, "invalid wire type: got {}", b)?,
            ErrorKind::InvalidBool(b) => write!(f, "invalid value {} for bool: must be 1 or 0", b)?,
            ErrorKind::NotEnoughBytes => write!(f, "input too short")?,
            ErrorKind::TooManyMessageFields => {
                write!(f, "message field count exceeds maximum of {}", MAX_MSG_LEN)?
            }
            ErrorKind::ListTooLong => write!(f, "list length exceeds maximum of {}", u32::MAX)?,
            ErrorKind::TooManyBytes => write!(f, "input too long")?,
            ErrorKind::InvalidUtf8 => write!(f, "invalid utf8")?,
            ErrorKind::Io(ref e) => write!(f, "io error: {}", e)?,
        };
        Ok(())
    }
}

pub trait Encode {
    fn encode<W: Write>(&self, w: W) -> Result<()>;
    fn encode_to_buf(&self, buf: &mut Vec<u8>) -> Result<()> {
        Encode::encode(self, buf)?;
        Ok(())
    }
    fn encode_to_vec(&self) -> Result<Vec<u8>> {
        let mut buf = vec![];
        self.encode_to_buf(&mut buf)?;
        Ok(buf)
    }
}

pub trait Decode: Sized {
    fn decode<R: Read>(r: R) -> Result<Self>;
    fn decode_from_buf(s: &[u8]) -> Result<Self> {
        let c = std::io::Cursor::new(s);
        Ok(Decode::decode(c)?)
    }
}
