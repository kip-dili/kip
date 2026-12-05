std::thread_local! {
    static CURRENT_SOURCE: std::cell::Cell<((&'static str, &'static str), usize)> =
        const { std::cell::Cell::new((("", ""), 0)) };
}

fn evaluation_epoch() -> usize {
    CURRENT_SOURCE.with(|current| current.get().1)
}

fn fail_unknown(start: usize, name: &str) -> ! {
    let message = if ENGLISH {
        format!("Evaluation error: {name} is not defined.")
    } else {
        format!("Değerleme hatası: {name} tanımlı değil.")
    };
    fail_evaluation(start, &message)
}

#[cold]
fn fail_evaluation(start: usize, message: &str) -> ! {
    if ENGLISH {
        eprintln!("{message}");
    } else {
        CURRENT_SOURCE.with(|current| {
            let ((path, source), _) = current.get();
            let prefix = &source[..source.floor_char_boundary(start.min(source.len()))];
            let line = prefix.bytes().filter(|&byte| byte == b'\n').count() + 1;
            let column = prefix
                .rsplit('\n')
                .next()
                .unwrap_or_default()
                .chars()
                .count()
                + 1;
            eprintln!("{path}:{line}:{column}: {message}");
        });
    }
    std::process::exit(1)
}

fn fail_io(start: usize, error: std::io::Error) -> ! {
    fail_evaluation(start, &error.to_string())
}

fn fail_random(start: usize, error: std::io::Error) -> ! {
    fail_evaluation(start, &error.to_string())
}

fn fail_invalid_primitive(start: usize, name: &str) -> ! {
    let message = if ENGLISH {
        format!("Evaluation error: could not perform primitive {name}.")
    } else {
        format!("Yerleşik işlem uygulanamadı: {name}")
    };
    fail_evaluation(start, &message)
}
