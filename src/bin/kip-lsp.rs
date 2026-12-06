fn main() -> Result<(), Box<dyn std::error::Error + Send + Sync>> {
    kip::language_server::run()
}
