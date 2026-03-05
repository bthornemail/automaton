#!/usr/bin/env python3
"""
Helper script for Scheme to interact with substrate database.
Can be called from Scheme via system calls.
"""

import sys
import json
import base64
from storage import store_cbs, get_cbs, get_cbs_bytes, init_db

def main():
    if len(sys.argv) < 2:
        print("Usage: scheme_db_helper.py <command> [args...]")
        sys.exit(1)
    
    command = sys.argv[1]
    
    if command == "store":
        # Store CBS: scheme_db_helper.py store <hash> <bytes_base64> <meta_json>
        if len(sys.argv) < 5:
            print("Usage: store <hash> <bytes_base64> <meta_json>")
            sys.exit(1)
        
        hash_val = sys.argv[2]
        bytes_b64 = sys.argv[3]
        meta_json = sys.argv[4]
        
        try:
            bytes_data = base64.b64decode(bytes_b64)
            meta = json.loads(meta_json)
            success = store_cbs(hash_val, bytes_data, meta)
            print("OK" if success else "ERROR")
        except Exception as e:
            print(f"ERROR: {e}")
            sys.exit(1)
    
    elif command == "get":
        # Get CBS: scheme_db_helper.py get <hash>
        if len(sys.argv) < 3:
            print("Usage: get <hash>")
            sys.exit(1)
        
        hash_val = sys.argv[2]
        cbs = get_cbs(hash_val)
        
        if cbs:
            result = {
                'bytes': cbs['bytes'],
                'meta': cbs['meta']
            }
            print(json.dumps(result))
        else:
            print("NOT_FOUND")
            sys.exit(1)
    
    elif command == "get_bytes":
        # Get raw bytes: scheme_db_helper.py get_bytes <hash>
        if len(sys.argv) < 3:
            print("Usage: get_bytes <hash>")
            sys.exit(1)
        
        hash_val = sys.argv[2]
        bytes_data = get_cbs_bytes(hash_val)
        
        if bytes_data:
            print(base64.b64encode(bytes_data).decode('utf-8'))
        else:
            print("NOT_FOUND")
            sys.exit(1)
    
    elif command == "init":
        # Initialize database
        init_db()
        print("OK")
    
    else:
        print(f"Unknown command: {command}")
        sys.exit(1)

if __name__ == "__main__":
    main()

