// fn imaginary() {}
pub trait Decode<T> {
    type Error;
    fn read(&self, input: T) -> Result<T, Self::Error>;
}
pub enum State<T> { Ready(T), Wait { reason: String }, Done }
pub struct Cache<T> { pub value: T, hidden: bool }
impl<T> Cache<T> where T: Clone {
    pub async fn fetch(&self) -> T {
        self.value.clone()
    }
    pub(crate) fn internal(&self) {}
}
#[macro_export]
macro_rules! café { () => { 42 } }
pub unsafe fn raw() {}
pub mod nested {
    pub const LIMIT: usize = 5;
    fn helper() {}
}
