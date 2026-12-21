use berry_bench::synth::{Profile, Target, generate};
use criterion::{Criterion, Throughput, criterion_group, criterion_main};
use rayon::prelude::*;
use std::hint::black_box;
use std::time::Duration;

fn build_ident_corpus() -> (Vec<String>, Vec<String>, Vec<String>) {
  let (text, _) = generate(0x00BE_FF11, Target::Entries(5_000), &Profile::default());
  let lf = berry::parse(&text).expect("parse synthetic corpus");
  let mut locators = Vec::with_capacity(10_000);
  let mut descriptors = Vec::with_capacity(10_000);
  let mut idents = Vec::with_capacity(10_000);

  for entry in lf.entries() {
    if let Some(res) = entry.resolution() {
      locators.push(res.raw().to_owned());
    }
    for desc in entry.descriptors() {
      descriptors.push(desc.to_string());
      idents.push(desc.ident().as_str().to_owned());
    }
  }
  (locators, descriptors, idents)
}

fn benchmark_ident_parsing(c: &mut Criterion) {
  let (locators, descriptors, idents) = build_ident_corpus();
  let mut group = c.benchmark_group("ident_parsing");
  group
    .sample_size(50)
    .warm_up_time(Duration::from_millis(500))
    .measurement_time(Duration::from_secs(2));

  group.throughput(Throughput::Elements(locators.len() as u64));
  group.bench_function("locator_parse", |b| {
    b.iter(|| {
      let mut ok = 0usize;
      for raw in &locators {
        if let Ok(loc) = berry::Locator::parse(black_box(raw.as_str())) {
          ok += loc.ident().as_str().len();
        }
      }
      ok
    });
  });

  group.throughput(Throughput::Elements(descriptors.len() as u64));
  group.bench_function("descriptor_parse", |b| {
    b.iter(|| {
      let mut ok = 0usize;
      for raw in &descriptors {
        if let Ok(desc) = berry::Descriptor::parse(black_box(raw.as_str())) {
          ok += desc.ident().as_str().len();
        }
      }
      ok
    });
  });

  group.throughput(Throughput::Elements(idents.len() as u64));
  group.bench_function("ident_parse", |b| {
    b.iter(|| {
      let mut ok = 0usize;
      for raw in &idents {
        if let Ok(ident) = berry::Ident::parse(black_box(raw.as_str())) {
          ok += ident.as_str().len();
        }
      }
      ok
    });
  });

  group.finish();
}

fn benchmark_ident_shape_cases(c: &mut Criterion) {
  let cases: &[(&str, &str, &str)] = &[
    ("short_unscoped", "lodash", "lodash@npm:4.17.21"),
    (
      "medium_scoped",
      "@babel/helper-module-imports",
      "@babel/helper-module-imports@npm:7.24.7",
    ),
    (
      "afm_scoped",
      "@atlassian/jira-frontend-issue-view-panel",
      "@atlassian/jira-frontend-issue-view-panel@npm:14.2.0",
    ),
  ];

  let mut group = c.benchmark_group("ident_shapes");
  group
    .sample_size(60)
    .warm_up_time(Duration::from_millis(400))
    .measurement_time(Duration::from_secs(2));
  group.throughput(Throughput::Elements(1));

  for &(label, ident_raw, loc_raw) in cases {
    group.bench_function(format!("ident_parse/{label}"), |b| {
      b.iter(|| berry::Ident::parse(black_box(ident_raw)).map_or(0, |i| i.as_str().len()));
    });

    group.bench_function(format!("locator_parse/{label}"), |b| {
      b.iter(|| berry::Locator::parse(black_box(loc_raw)).map_or(0, |l| l.ident().as_str().len()));
    });
  }

  group.finish();
}

#[inline]
fn entry_work(entry: &berry::EntryView<'_>) -> usize {
  let mut acc = entry.version().map_or(0, str::len);
  if let Some(res) = entry.resolution() {
    acc += res.raw().len();
  }
  for dep in entry.dependencies() {
    acc += dep.ident().as_str().len() + dep.range().len();
  }
  acc
}

fn benchmark_par_entries_threshold(c: &mut Criterion) {
  let mut group = c.benchmark_group("par_entries_threshold");
  group
    .sample_size(40)
    .warm_up_time(Duration::from_millis(500))
    .measurement_time(Duration::from_secs(2));

  let profile = Profile::default();
  for count in [100usize, 500, 1_000, 2_048, 4_096, 10_000] {
    let (text, _) = generate(0x00BE_FF11, Target::Entries(count), &profile);
    let lf = berry::parse(&text).expect("parse synthetic lockfile");
    group.throughput(Throughput::Elements(lf.len() as u64));

    group.bench_function(format!("seq/{count}"), |b| {
      b.iter(|| {
        let sum: usize = black_box(&lf).entries().map(|e| entry_work(&e)).sum();
        sum
      });
    });

    group.bench_function(format!("par/{count}"), |b| {
      b.iter(|| {
        let sum: usize = black_box(&lf).par_entries().map(|e| entry_work(&e)).sum();
        sum
      });
    });
  }

  group.finish();
}

criterion_group!(
  benches,
  benchmark_ident_parsing,
  benchmark_ident_shape_cases,
  benchmark_par_entries_threshold,
);
criterion_main!(benches);
