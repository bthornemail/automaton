"""
Substrate Storage - SQLite database interface for content-addressed storage
Provides shared storage accessible by both Python services and Scheme runtime
"""

import sqlite3
import json
import base64
from typing import Optional, Dict, Any, List
from pathlib import Path
import os

# Database path - use environment variable or default location
DB_PATH = os.getenv("MLSS_DB_PATH", "/tmp/mlss_substrate.db")

def get_db_path() -> str:
    """Get database path, creating directory if needed."""
    db_path = Path(DB_PATH)
    db_path.parent.mkdir(parents=True, exist_ok=True)
    return str(db_path)

def init_db():
    """Initialize the substrate database schema."""
    conn = sqlite3.connect(get_db_path())
    cursor = conn.cursor()
    
    # Content store table: hash -> CBS object
    cursor.execute("""
        CREATE TABLE IF NOT EXISTS content_store (
            hash TEXT PRIMARY KEY,
            cbs_data BLOB NOT NULL,
            meta_data TEXT NOT NULL,
            created_at TEXT NOT NULL,
            updated_at TEXT NOT NULL
        )
    """)
    
    # Index for faster lookups
    cursor.execute("""
        CREATE INDEX IF NOT EXISTS idx_content_store_hash 
        ON content_store(hash)
    """)
    
    conn.commit()
    conn.close()

def store_cbs(hash: str, cbs_data: bytes, meta: Dict[str, Any]) -> bool:
    """
    Store CBS object in database.
    
    Args:
        hash: Content hash (SHA3-256 hex string)
        cbs_data: Serialized CBS bytes
        meta: Metadata as dictionary
        
    Returns:
        True if successful, False otherwise
    """
    try:
        conn = sqlite3.connect(get_db_path())
        cursor = conn.cursor()
        
        import datetime
        now = datetime.datetime.utcnow().isoformat() + "Z"
        meta_json = json.dumps(meta)
        
        cursor.execute("""
            INSERT OR REPLACE INTO content_store 
            (hash, cbs_data, meta_data, created_at, updated_at)
            VALUES (?, ?, ?, 
                COALESCE((SELECT created_at FROM content_store WHERE hash = ?), ?),
                ?)
        """, (hash, cbs_data, meta_json, hash, now, now))
        
        conn.commit()
        conn.close()
        return True
    except Exception as e:
        print(f"Error storing CBS: {e}")
        return False

def get_cbs(hash: str) -> Optional[Dict[str, Any]]:
    """
    Retrieve CBS object from database by hash.
    
    Args:
        hash: Content hash (SHA3-256 hex string)
        
    Returns:
        Dictionary with 'bytes' (base64) and 'meta' keys, or None if not found
    """
    try:
        conn = sqlite3.connect(get_db_path())
        cursor = conn.cursor()
        
        cursor.execute("""
            SELECT cbs_data, meta_data FROM content_store
            WHERE hash = ?
        """, (hash,))
        
        row = cursor.fetchone()
        conn.close()
        
        if row:
            cbs_data, meta_json = row
            meta = json.loads(meta_json)
            return {
                'bytes': base64.b64encode(cbs_data).decode('utf-8'),
                'meta': meta
            }
        return None
    except Exception as e:
        print(f"Error retrieving CBS: {e}")
        return None

def get_cbs_bytes(hash: str) -> Optional[bytes]:
    """
    Retrieve raw CBS bytes from database by hash.
    
    Args:
        hash: Content hash (SHA3-256 hex string)
        
    Returns:
        Raw bytes or None if not found
    """
    try:
        conn = sqlite3.connect(get_db_path())
        cursor = conn.cursor()
        
        cursor.execute("""
            SELECT cbs_data FROM content_store
            WHERE hash = ?
        """, (hash,))
        
        row = cursor.fetchone()
        conn.close()
        
        if row:
            return row[0]
        return None
    except Exception as e:
        print(f"Error retrieving CBS bytes: {e}")
        return None

# Initialize database on module import
init_db()

