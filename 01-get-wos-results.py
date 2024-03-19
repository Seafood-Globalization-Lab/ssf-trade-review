# NONE OF THIS WORKS.
from wos import WosClient

wos_client = WosClient()

# connect to the WOS server
wos_client.connect()


import wos
from wos import WosClient
import wos.utils
with WosClient('JohnDoe', '12345') as client:
    print(wos.utils.query(client, 'AU=Knuth Donald'))
    
