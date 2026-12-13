#include <node.h>
#include <v8.h>
#include <array>
#include <vector>
#include <string_view>
#include <memory>
#include <cstdint>
#include <cstring>
#include <stdexcept>

// Benchmark-only addon. Uses public V8 headers from the exact Node release,
 // not the stable Node-API. See README.md before running.
extern "C" bool berry_v8_research_encode(const uint8_t*, size_t, uint8_t*, size_t);

namespace {
using namespace v8;
using SV = std::string_view;
static constexpr SV names[]={"version","resolution","checksum","conditions","languageName","linkType","dependencies","peerDependencies","bin","dependenciesMeta","peerDependenciesMeta","cacheKey","built","optional","unplugged","__metadata"};
static constexpr SV literals[]={"node","hard","soft","unknown","true","false",""};

template<class T,size_t N=24>
struct Inline {
 std::array<Local<T>,N> small{};
 std::vector<Local<T>> heap;
 size_t n=0;
 explicit Inline(size_t count) {if(count>N)heap.reserve(count);}
 void push(Local<T> item){
   if(!heap.capacity() && n==N){heap.reserve(N*2);heap.assign(small.begin(),small.end());}
   if(heap.capacity())heap.push_back(item);else small[n]=item;
   ++n;
 }
 Local<T>* data(){return heap.capacity()?heap.data():small.data();}
};
struct Pair {
 Inline<Name> names;
 Inline<Value> values;
 explicit Pair(size_t capacity):names(capacity),values(capacity){}
 void add(Local<Name> k, Local<Value> v){names.push(k);values.push(v);}
};
struct Slot { SV s; Local<String> value; };

class Reader {
 Isolate* isolate;
 Local<Context> ctx;
 Local<Value> proto;
 SV src, side;
 const unsigned char *bytes;
 size_t at=4,end=0;
 const char* tail=nullptr;
 uint32_t chunks=1, width=0;
 std::array<Local<String>,16> strings;
 std::array<Local<String>,7> fixed;
 std::unique_ptr<Slot[]> keyCache;
 std::unique_ptr<Slot[]> valueCache;


 uint32_t word(){
  if(at+4>end)throw std::range_error("short tape");
  uint32_t w=0;std::memcpy(&w,bytes+at,4);at+=4;return w;
 }
 SV span(SV input,uint32_t off,uint32_t count){
  if(off>input.size()||count>input.size()-off)throw std::range_error("bad span");
  return input.substr(off,count);
 }
 SV view(uint32_t w) {
  if(w<0x80000000U)return span(src,w&0x1ffffffU,w>>25);
  if(w<0xc0000000U)return span(src,w&0x3fffffffU,word());
  if(w<0xf0000000U){
    const auto back=w&0x3fffffffU;
    if(back>side.size())throw std::range_error("bad backwards span");
    return span(side,static_cast<uint32_t>(side.size()-back),word());
  }
  throw std::range_error("expected token");
 }
 static uint32_t hash(SV s) {
  uint32_t a=0,b=0;
  const size_t len=s.size();
  if(len>=4){std::memcpy(&a,s.data(),4);std::memcpy(&b,s.data()+len-4,4);}
  else if(len){std::memcpy(&a,s.data(),len);}
  uint32_t h=(a*0x9e3779b1U)^(b*0x85ebca6bU)^(static_cast<uint32_t>(len)*0xc2b2ae35U);
  return h^(h>>16);
 }
 Local<String> make(SV s,bool key) {
  Local<String> out;
  if(!String::NewFromOneByte(isolate,reinterpret_cast<const uint8_t*>(s.data()),key?NewStringType::kInternalized:NewStringType::kNormal,static_cast<int>(s.size())).ToLocal(&out))throw std::range_error("bad string");
  return out;
 }
 Local<String> cache(SV s,bool key) {
   if(!keyCache || s.size()>48)return make(s,key);
   auto& slot=(key?keyCache:valueCache)[hash(s)&32767];
   if(!slot.value.IsEmpty() && slot.s==s)return slot.value;
   slot.s=s;slot.value=make(s,key);return slot.value;
 }
 Local<String> token(bool key=false) {
   const uint32_t w=word();
   if(w>=0xf0000000U){
     const auto i=w&0x0fffffffU;
     if(i>=fixed.size())throw std::range_error("bad literal");
     return fixed[i];
   }
   return cache(view(w),key);
 }
 Local<Object> object(Pair& p){
  Local<Object> out=Object::New(isolate,proto,p.names.data(),p.values.data(),p.names.n);
  if(out.IsEmpty())throw std::range_error("could not create dictionary");
  return out;
 }
 Local<Object> fixedobj(Pair& p){
  auto out=Object::New(isolate);
  for(size_t i=0;i<p.names.n;i++){
    if(!out->CreateDataProperty(ctx,p.names.data()[i],p.values.data()[i]).FromMaybe(false))throw std::range_error("failed property");
  }
  return out;
 }
 Local<Object> flags(bool peer){
  const auto mask=word();
  if(mask>63)throw std::range_error("bad flags");
  Pair list(3);
  if(peer)list.add(strings[13],fixed[mask?4:5]);
  else {
   if(mask&3)list.add(strings[12],fixed[(mask&2)?4:5]);
   if(mask&12)list.add(strings[13],fixed[(mask&8)?4:5]);
   if(mask&48)list.add(strings[14],fixed[(mask&32)?4:5]);
  }
  return fixedobj(list);
 }
 Local<Object> dictionary(int kind){
  const auto count=word();
  if(count>(end-at)/4)throw std::range_error("bad dictionary length");
  Pair list(count);
  for(uint32_t i=0;i<count;++i){
    const auto key=token(true);
    if(kind==0)list.add(key,token());
    else list.add(key,flags(kind==2));
  }
  return object(list);
 }
 Local<Object> pkg(){
  const auto mask=word();
  if((mask&~4095U)!=0U)throw std::range_error("bad package mask");
  Pair p(11);
  for(unsigned i=0;i<5;i++)if(mask&(1U<<i))p.add(strings[i],token());
  if(mask&32)p.add(strings[5],fixed[(mask&2048)?2:1]);
  for(unsigned i=6;i<9;i++)if(mask&(1U<<i))p.add(strings[i],dictionary(0));
  if(mask&512)p.add(strings[9],dictionary(1));
  if(mask&1024)p.add(strings[10],dictionary(2));
  return fixedobj(p);
 }
 void begin(const char *b,size_t n){
   if(n<8)throw std::range_error("short header");
   bytes=reinterpret_cast<const unsigned char*>(b); at=8;
   uint32_t boundary, appendix;
   std::memcpy(&boundary,b,4); std::memcpy(&appendix,b+4,4); end=boundary;
   if(end<8||end>n||(end&3)||appendix<end||appendix>n)
     throw std::range_error("bad stripe boundaries");
   side=SV(b+appendix,n-appendix);
 }
 public:
 Reader(Isolate* i,Local<Context> c,SV s,const char *b,size_t n)
     :isolate(i),ctx(c),proto(Object::New(i)->GetPrototype()),src(s),bytes(nullptr){
   if(n<8)throw std::range_error("short stripes");
   std::memcpy(&chunks,b,4); std::memcpy(&width,b+4,4);
   if(chunks==0||chunks>4||width<8||static_cast<size_t>(chunks)>(n-8)/width)
     throw std::range_error("invalid stripes");
   tail=b+8;
   begin(tail,width);
   for(size_t j=0;j<strings.size();++j)strings[j]=make(names[j],true);
   for(size_t j=0;j<fixed.size();++j)fixed[j]=make(literals[j],true);
   keyCache=std::make_unique<Slot[]>(32768);
   valueCache=std::make_unique<Slot[]>(32768);
 }
 Local<Object> run(){
   Pair root(src.size()/768);
   Pair md(2);
   const auto m=word();
   md.add(strings[0],token());
   if(m>1)throw std::range_error("bad metadata mask");
   if(m)md.add(strings[11],token());
   root.add(strings[15],fixedobj(md));
   for(uint32_t shard=0;;++shard){
     if(shard!=0)begin(tail+static_cast<size_t>(shard)*width,width);
     while(at<end){
       const auto k=token(true);
       root.add(k,pkg());
     }
     if(shard+1>=chunks)break;
   }
   return object(root);
 }
};

// A single optional benchmark entrypoint. JavaScript supplies an immutable
// string only; the Rust encoder sees two private vectors, not JS memory.
void Parse(const FunctionCallbackInfo<Value>& args) {
  auto* isolate=args.GetIsolate();
  if(args.Length()!=1 || !args[0]->IsString()){
    isolate->ThrowException(Exception::TypeError(
      String::NewFromUtf8Literal(isolate,"Expected a lockfile string")));
    return;
  }
  auto input=args[0].As<String>();
  const auto n=static_cast<size_t>(input->Length());
  if(n==0 || n>64000000 || !input->ContainsOnlyOneByte()){
    args.GetReturnValue().SetNull();
    return;
  }
  try {
    std::vector<uint8_t> source(n);
    input->WriteOneByteV2(isolate,0,static_cast<uint32_t>(n),source.data());
    // Match the prototype's bounded arena; filling failures fall back.
    std::vector<uint8_t> scratch((n+1)/2+4096);
    if(!berry_v8_research_encode(source.data(),source.size(),scratch.data(),scratch.size())){
      args.GetReturnValue().SetNull();
      return;
    }

    Reader reader(isolate,isolate->GetCurrentContext(),
      SV(reinterpret_cast<const char*>(source.data()),source.size()),
      reinterpret_cast<const char*>(scratch.data()),scratch.size());
    args.GetReturnValue().Set(reader.run());
  } catch(const std::exception&) {
    isolate->ThrowException(Exception::Error(
      String::NewFromUtf8Literal(isolate,"Private V8 benchmark could not materialize its encoded lockfile")));
  }
}
} // namespace

NODE_MODULE_INIT(/* exports, module, context */){
  NODE_SET_METHOD(exports,"parseAscii",Parse);
}
