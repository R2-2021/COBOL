# YouTube 検索用
import os
import requests
file_path = os.path.join("youtube.XXXX.html")
res = requests.get('https://www.youtube.com/channel/UCPENYtHg4Xhmm6oX8zaQA7Q')
with open(file_path,'w',encoding='utf8') as file:
    file.write(res.text)
