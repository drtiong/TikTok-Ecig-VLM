import os
import json
import time
import datetime
import pandas as pd
from dotenv import load_dotenv
from google import genai
from google.genai import types

load_dotenv()  # reads GEMINI_API_KEY from .env if present
API_KEY = os.environ.get("GEMINI_API_KEY")
if not API_KEY:
    raise ValueError("GEMINI_API_KEY is missing.")

client = genai.Client(api_key=API_KEY)

MODEL_ID = "gemini-3.1-pro-preview"
PROMPT_VERSION = "v1_codebook"
CACHE_INFO_FILE = "cache_info.json"

# Relative Paths
VIDEO_FOLDER = os.path.join("data", "test_run")
CACHE_FOLDER = os.path.join("output", "frame_cache")
FINAL_CSV = os.path.join("output", "sample_gemini_result.csv")
JSON_LOG = os.path.join("output", f"log_{PROMPT_VERSION}.json")

# ==========================================
# HELPER FUNCTIONS
# ==========================================
def clean_json(text):
    s = text.find('{')
    e = text.rfind('}')
    return text[s:e + 1] if s != -1 else text.strip()
    
VALID_RESULTS = {"yes", "no", "unsure"}

def export_to_csv(results_dict, primary_path):
    # Permitted model outputs are yes / no / unsure (see prompt/user_prompt_schema.py).
    # A missing or invalid classification is exported as "error", never as "no"
     # "unsure" and "error" are written as-is (see 04_model_performance_analysis.py).
    rows = []
    cats = ["product_placement", "youth_appeal", "viral_marketing", "event_sponsorship", "localization"]
    for fname, analysis in results_dict.items():
        row = {'filename': fname}
        for cat in cats:
            details = analysis.get(cat) if isinstance(analysis, dict) else None
            details = details if isinstance(details, dict) else {}
            result = str(details.get('result', '')).strip().lower()
            row[f"{cat}_result"] = result if result in VALID_RESULTS else "error"
            row[f"{cat}_reasoning"] = details.get('reasoning', '')
        rows.append(row)
    pd.DataFrame(rows).to_csv(primary_path, index=False)

def is_cache_expired_error(exc):
"""True if the API error says the context cache is gone (TTL expired or deleted). The API reports an expired cache as "not found" / 
permission denied for the cached content, so match on the message. The exact wording is not guaranteed; if a different message is 
returned, the guard does not trigger and the normal retry loop applies."""
    msg = str(exc).lower()
    mentions_cache = "cachedcontent" in msg or "cached content" in msg or "cached_content" in msg
    gone = any(k in msg for k in ("not found", "expired", "permission", "404", "403"))
    return mentions_cache and gone

def get_cached_frames(v_name):
    """Loads frames previously saved by 01_frame_extraction.py"""
    c_dir = os.path.join(CACHE_FOLDER, v_name)
    if os.path.exists(c_dir):
        files = sorted([f for f in os.listdir(c_dir) if f.endswith('.jpg')])
        target_files = files[:15]
        return [types.Part.from_bytes(data=open(os.path.join(c_dir, f), 'rb').read(), mime_type='image/jpeg') for f in target_files]
    return []

# ==========================================
# EXECUTION
# ==========================================
# Retrieve Cache Name
cache_name = None
if os.path.exists(CACHE_INFO_FILE):
    with open(CACHE_INFO_FILE, "r") as f:
        cache_name = json.load(f).get("cache_name")
else:
    raise SystemExit("No active cache found. Run src/02_codebook_pdf_caching.py first "
                     "(without the cache the model would not receive the codebook).")
    
# Load Resume Log
if os.path.exists(JSON_LOG):
    with open(JSON_LOG, 'r') as f:
        all_results = json.load(f)
else:
    all_results = {}

video_files = [f for f in os.listdir(VIDEO_FOLDER) if f.endswith(('.mp4', '.mov', '.avi'))]
total_videos = len(video_files)
start_run_time = time.time()
processed_count = 0

print("-" * 50)
print(f"🚀 Batch Audit Started at {datetime.datetime.now().strftime('%H:%M:%S')}")
print("-" * 50)

for filename in video_files:
# Videos recorded as failed ("_error") in the checkpoint log are retried on the next run
    if filename in all_results and "_error" not in all_results[filename]:
         processed_count += 1
         continue

    frames = get_cached_frames(filename)
    if not frames:
        print(f"⏭️ Skipping {filename}: No extracted frames found.")
        continue

    retries = 0
    wait = 30
    success = False

    while not success and retries < 5:
        try:
            response = client.models.generate_content(
                model=MODEL_ID,
                contents=frames,
                config=types.GenerateContentConfig(
                    cached_content=cache_name if cache_name else None,
                    response_mime_type="application/json"
                )
            )

            all_results[filename] = json.loads(clean_json(response.text))
            processed_count += 1

            elapsed = time.time() - start_run_time
            avg_time = elapsed / processed_count
            eta = str(datetime.timedelta(seconds=int(avg_time * (total_videos - processed_count))))

            with open(JSON_LOG, 'w') as f:
                json.dump(all_results, f, indent=4)
            export_to_csv(all_results, FINAL_CSV)

            print(f"✅ [{processed_count}/{total_videos}] {filename} | ETA: {eta}")
            success = True
            time.sleep(1)

        except Exception as e:
             if is_cache_expired_error(e):
                # Not a problem with this video: every remaining request would fail the same way 
                # and wait ~15 minutes each, so stop now. Progress is already in the checkpoint log
               if os.path.exists(CACHE_INFO_FILE):  
                   os.remove(CACHE_INFO_FILE)  # stale cache reference
                raise SystemExit(
                    f"\n🛑 The context cache has expired or no longer exists (TTL is 4 hours): {str(e)[:200]}\n"
                    f"   Stopped at {filename} after {processed_count} of {total_videos} videos. "
                   f"Progress is saved in {JSON_LOG}.\n"
                    "   Run src/02_codebook_pdf_caching.py to create a new cache, then run this script again; "
                   "completed videos are skipped.")
            retries += 1
            print(f"⚠️ {filename} Attempt {retries} Error: {str(e)[:100]}")
           if retries >= 5:
             # Unresolved after five attempts: record it in the checkpoint log (exported as "error")
                all_results[filename] = {"_error": str(e)[:300]}
                with open(JSON_LOG, 'w') as f:     
                    json.dump(all_results, f, indent=4) 
               export_to_csv(all_results, FINAL_CSV)
               break     
            time.sleep(wait)
            wait *= 2

# Cleanup
if cache_name:
    client.caches.delete(name=cache_name)
    os.remove(CACHE_INFO_FILE)
    print("🗑️ Cache cleared to prevent idle storage fees.")

print("✨ Audit Complete.")
