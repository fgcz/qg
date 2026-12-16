"""ASGI entry point for the authenticated B-Fabric queue app."""

import os

from qg.logging_setup import configure_logging
from qg.web.portal import portal_app

configure_logging()
app = portal_app(mount_path=os.environ.get("QG_MOUNT_PATH", "/queue-gen"))
