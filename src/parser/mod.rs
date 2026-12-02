use std::{
    cell::RefCell,
    fs::File,
    io::{self, BufRead, BufReader},
    path::{Path, PathBuf},
    rc::Rc,
};

#[derive(Clone)]
pub struct Source<R> {
    pub reader: Rc<RefCell<R>>,
    pub source: Rc<RefCell<String>>,
    pub cursor: usize,
    pub filename: Option<Rc<PathBuf>>,
}
impl<R: BufRead> Source<R> {
    pub fn new<P: AsRef<Path>>(reader: R, filename: Option<P>) -> Self {
        Self {
            reader: Rc::new(RefCell::new(reader)),
            source: Rc::new(RefCell::new(String::new())),
            cursor: 0,
            filename: filename.map(|r| Rc::new(r.as_ref().to_owned())),
        }
    }
}
impl Source<BufReader<File>> {
    pub fn from_file(filename: impl AsRef<Path>) -> io::Result<Self> {
        Ok(Self::new(
            BufReader::new(File::open(&filename)?),
            Some(filename),
        ))
    }
}
