//! Private, bounded encoder for the local V8 benchmark; not a wire format.
use berry::{Descriptors, EntryView, LinkType, Lockfile};
use std::borrow::Cow;

struct Tape<'source,'scratch> {
  source: &'source str,
  buffer: &'scratch mut [u8],
  front: usize,
  back: usize,
  incomplete: bool,
}
impl Tape<'_, '_> {
  #[inline]
  fn word(&mut self, w:u32) {
    if self.back-self.front < 4 { self.incomplete=true; return; }
    self.buffer[self.front..self.front+4].copy_from_slice(&w.to_le_bytes());
    self.front+=4;
  }
  fn token(&mut self, text:&str) {
    if let Some(off)=(text.as_ptr() as usize).checked_sub(self.source.as_ptr() as usize)
        .filter(|off| *off<=self.source.len() && text.len()<=self.source.len()-*off) {
      if text.len()<64 && off<1<<25 {
        self.word((off as u32) | ((text.len() as u32)<<25));
      } else {
        self.word(0x8000_0000 | off as u32);
        self.word(text.len() as u32);
      }
      return;
    }
    let code=match text{"node"=>0,"hard"=>1,"soft"=>2,"unknown"=>3,"true"=>4,"false"=>5,""=>6,_=>7};
    if code<7 {
      self.word(0xf000_0000 | code);
    } else {
      if text.len().saturating_add(8) > self.back-self.front || !text.is_ascii() {
        self.incomplete=true;
        return;
      }
      self.back-=text.len();
      self.buffer[self.back..self.back+text.len()].copy_from_slice(text.as_bytes());
      self.word(0xc000_0000 | ((self.buffer.len()-self.back) as u32));
      self.word(text.len() as u32);
    }
  }
  fn flags(&mut self) -> usize { let m=self.front; self.word(0); m }
  fn finish_flags(&mut self, pos:usize, mask:u32){if !self.incomplete {self.buffer[pos..pos+4].copy_from_slice(&mask.to_le_bytes());}}

  fn deps<'l>(&mut self, deps:impl ExactSizeIterator<Item=berry::Descriptor<'l>>){
    self.word(deps.len() as u32);
    for value in deps {
      self.token(value.ident().as_str());
      self.token(value.range());
    }
  }
}

fn offset(source: &str, entry: EntryView<'_>) -> Option<usize> {
  let raw = entry.descriptors().first()?.raw()?;
  (raw.as_ptr() as usize).checked_sub(source.as_ptr() as usize)
}
fn descriptor_key(descriptors: Descriptors<'_>) -> Cow<'_, str> {
  let mut items = descriptors.iter();
  if items.len() == 1 && let Some(raw) = items.next().and_then(|item| item.raw()) {
    return Cow::Borrowed(raw);
  }
  let mut key=String::new();
  for (i,value) in descriptors.iter().enumerate(){
    if i!=0 { key.push_str(", "); }
    if let Some(raw)=value.raw(){key.push_str(raw);}
    else { use std::fmt::Write; let _=write!(key,"{value}");}
  }
  Cow::Owned(key)
}

fn package(t: &mut Tape<'_, '_>, entry: EntryView<'_>, input: Option<&str>){
  let pos=t.flags();
  let mut mask=0u32;
  for (i,value) in [entry.version(),entry.resolution(),entry.checksum()].into_iter().enumerate(){
    if let Some(v)=value {mask|=1<<i; t.token(v);}
  }
  if let Some(conditions)=entry.conditions(){
    let decoded = conditions.starts_with('"').then(|| serde_json::from_str::<String>(conditions).ok()).flatten();
    mask|=8; t.token(decoded.as_deref().unwrap_or(conditions));
  }
  let lang=entry.language_name();
  if lang!="unknown"||input.is_none_or(|text|text.contains("\n  languageName:")){
    mask|=16;t.token(lang);
  }
  match entry.link_type(){
    LinkType::Soft=>{mask|=32|2048;},
    LinkType::Hard if input.is_none_or(|text|text.contains("\n  linkType:"))=>{mask|=32;},
    LinkType::Hard=>{},
  }
  let deps=entry.dependencies().iter();
  if deps.len()!=0 {mask|=64;t.deps(deps);}
  let peers=entry.peer_dependencies().iter();
  if peers.len()!=0 {mask|=128;t.deps(peers);}
  let bins=entry.bin().iter();
  if bins.len()!=0{
    mask|=256; t.word(bins.len() as u32);
    for (n,p) in bins {t.token(n);t.token(p);}
  }
  let dep_meta=entry.dependencies_meta().iter();
  if dep_meta.len()!=0{
    mask|=512;t.word(dep_meta.len() as u32);
    for(ident,value) in dep_meta{
      t.token(ident.as_str());
      let flags=[value.built,value.optional,value.unplugged].into_iter().enumerate().fold(0,|a,(i,v)|a|match v{None=>0,Some(false)=>1<<(i*2),Some(true)=>2<<(i*2)});
      t.word(flags);
    }
  }
  let peer_meta=entry.peer_dependencies_meta().iter();
  if peer_meta.len()!=0{
    mask|=1024;t.word(peer_meta.len() as u32);
    for(ident,value) in peer_meta{
      t.token(ident.as_str());t.word(u32::from(value.optional));
    }
  }
  t.finish_flags(pos,mask);
}
use rayon::prelude::*;

fn fill(tape: &mut [u8], source: &str, entries: &[EntryView<'_>], last: usize, meta: Option<(&str, &str)>) -> bool {
  if tape.len()<8 {return false;}
  let back=tape.len();
  let mut t=Tape {source,buffer:tape,front:8,back,incomplete:false};
  if let Some((version,key))=meta {
    t.word(u32::from(!key.is_empty()));
    t.token(version);
    if !key.is_empty(){t.token(key);}
  }
  for (i,&entry) in entries.iter().enumerate(){
    let key=descriptor_key(entry.descriptors());t.token(&key);
    let end=entries.get(i+1).and_then(|next|offset(source,*next)).unwrap_or(last);
    let in_entry=offset(source,entry).and_then(|start|source.get(start..end));
    package(&mut t,entry,in_entry);
    if t.incomplete {return false;}
  }
  t.buffer[..4].copy_from_slice(&(t.front as u32).to_le_bytes());
  t.buffer[4..8].copy_from_slice(&(t.back as u32).to_le_bytes());
  true
}

pub(crate) fn encode(lockfile: &Lockfile<'_>, buffer: &mut [u8]) -> bool {
  if lockfile.has_instance_graph() || !lockfile.compact().is_empty() {
    return false;
  }
  if !lockfile.remaining().trim().is_empty() { return false; }
  let source=lockfile.source();
  if !source.is_ascii()||source.len()>64_000_000||buffer.len()<128||buffer.len()>256_000_000 {return false;}
  let entries:Vec<_>=lockfile.entries().collect();
  let n=entries.len();
  let count=4usize.min(n.max(1));
  let width=((buffer.len()-8)/count)&!3;
  let each=n.div_ceil(count);
  let meta=lockfile.metadata();
  buffer[..4].copy_from_slice(&(count as u32).to_le_bytes());
  buffer[4..8].copy_from_slice(&(width as u32).to_le_bytes());
  buffer[8..8+count*width].par_chunks_mut(width).enumerate().all(|(i,part)|{
    let a=(i*each).min(n);
    let b=(a+each).min(n);
    let last=entries.get(b).and_then(|e|offset(source,*e)).unwrap_or(source.len());
    fill(part,source,&entries[a..b],last,(i==0).then_some((meta.version,meta.cache_key)))
  })
}
