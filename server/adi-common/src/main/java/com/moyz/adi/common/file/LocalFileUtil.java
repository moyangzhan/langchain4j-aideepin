package com.moyz.adi.common.file;

import cn.hutool.core.img.ImgUtil;
import com.moyz.adi.common.entity.AdiFile;
import com.moyz.adi.common.enums.ContentTypePrefix;
import com.moyz.adi.common.exception.BaseException;
import com.moyz.adi.common.security.acl.EgressAcl;
import com.moyz.adi.common.security.acl.EgressUrlFetcher;
import lombok.extern.slf4j.Slf4j;
import org.apache.commons.io.FileUtils;
import org.apache.commons.lang3.tuple.ImmutablePair;
import org.apache.commons.lang3.tuple.Pair;
import org.springframework.util.StringUtils;
import org.springframework.web.multipart.MultipartFile;
import ws.schild.jave.MultimediaObject;
import ws.schild.jave.info.MultimediaInfo;

import javax.imageio.ImageIO;
import java.awt.image.BufferedImage;
import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.NoSuchFileException;
import java.nio.file.Path;
import java.nio.file.Paths;

import static com.moyz.adi.common.enums.ErrorEnum.*;

@Slf4j
public class LocalFileUtil {

    /**
     * @param file    文件 / File
     * @param dir     存放目录 / Storage directory
     * @param newName 文件名（包括后缀） / File name (including extension)
     * @return 文件路径及后缀 / File path and extension
     */
    public static Pair<String, String> saveToLocal(MultipartFile file, String dir, String newName) {
        if (file.isEmpty()) {
            log.info("save to local,file is empty");
            throw new BaseException(A_FILE_NOT_EXIST);
        }
        String fileName = StringUtils.cleanPath(file.getOriginalFilename());
        String fileExt = getFileExtension(fileName);
        log.info("save to local,original name:{},new name:{}", fileName, newName);
        String filePath = dir + newName + "." + fileExt;
        try {
            // 将文件保存到目标路径
            // Save file to target path
            file.transferTo(new File(filePath).getAbsoluteFile());
        } catch (IOException e) {
            log.error("save to local error", e);
            throw new BaseException(B_SAVE_FILE_ERROR);
        }
        return new ImmutablePair<>(filePath, fileExt);
    }

    /**
     * @param file     文件 / File
     * @param dir      存放目录 / Storage directory
     * @param fileName 文件名 / File name
     * @return 路径及后缀 / Path and extension
     */
    public static Pair<String, String> saveToLocal(byte[] file, String dir, String fileName) {
        if (file.length == 0) {
            log.info("save to local,file is empty");
            throw new BaseException(A_FILE_NOT_EXIST);
        }
        String fileExt = getFileExtension(fileName);
        log.info("save to local,name:{}", fileName);
        String pathName = dir + fileName;
        try (FileOutputStream fos = new FileOutputStream(pathName)) {
            fos.write(file);
        } catch (IOException e) {
            log.error("Failed to save file", e);
            throw new BaseException(B_SAVE_FILE_ERROR);
        }
        return new ImmutablePair<>(pathName, fileExt);
    }

    /**
     * 读取图片到BufferedImage
     * Read image to BufferedImage
     *
     * @param adiFile        图片实体类 / Image entity
     * @param thumbnail      读取的是缩略图 / Whether reading thumbnail
     * @param thumbnailsPath 缩略图路径 / Thumbnail path
     * @return 图片内容 / Image content
     */
    public static BufferedImage readLocalImage(AdiFile adiFile, boolean thumbnail, String thumbnailsPath) {
        try {
            String currentFilePath = adiFile.getPath();
            if (thumbnail) {
                currentFilePath = thumbnailsPath + adiFile.getUuid() + "." + adiFile.getExt();
//Create if not exists
                //不存在则创建
                // Create if not exists
                if (new File(adiFile.getPath()).exists() && !new File(currentFilePath).exists()) {
                    ImgUtil.scale(
                            cn.hutool.core.io.FileUtil.file(adiFile.getPath()),
                            cn.hutool.core.io.FileUtil.file(currentFilePath),
                            0.2f
                    );
                }
            }
            return ImageIO.read(new File(currentFilePath));
        } catch (IOException e) {
            log.error("read image error", e);
            throw new BaseException(B_IO_EXCEPTION);
        }
    }

    public static byte[] readBytes(String localPath) {
        try {
            return FileUtils.readFileToByteArray(new File(localPath));
        } catch (NoSuchFileException noSuchFileException) {
            log.error("file not found", noSuchFileException);
            throw new BaseException(A_FILE_NOT_EXIST);
        } catch (IOException e) {
            throw new RuntimeException(e);
        }
    }

    public static String getFileExtension(String fileName) {
        try {
            int dotIndex = fileName.lastIndexOf(".");
            if (dotIndex == -1 || dotIndex == fileName.length() - 1) {
                // 文件名中没有后缀或者 . 位于文件名的末尾
                // No extension in filename or dot is at the end
                return "";
            } else {
// Handle case 1: xxx.com/xxx
                // 处理场景1： xxx.com/xxx
                int endIndex = fileName.indexOf("?");
                if (endIndex == -1) {
                    endIndex = fileName.length();
                } else {
// Handle case 2: xxx.com/xxx.png?xxx.xxx.xxx
                    // 处理场景2： xxx.com/xxx.png?xxx.xxx.xxx
                    // Handle case 2: xxx.com/xxx.png?xxx.xxx.xxx
                    String tmpUrl = fileName.substring(0, endIndex);
                    dotIndex = tmpUrl.lastIndexOf(".");
                }
                return fileName.substring(dotIndex + 1, endIndex);
            }
        } catch (Exception e) {
            log.error("getFileExtension error", e);
        }
        return "";
    }

    public static Pair<String, String> getNameAndExt(String pathOrUrl) {
        int idx = pathOrUrl.lastIndexOf("/");
        if (idx == -1) {
            idx = pathOrUrl.indexOf("\\");
        }
        String name = pathOrUrl.substring(idx + 1);
        return Pair.of(name, getFileExtension(name));
    }

    public static boolean checkIfExist(String filePath) {
        Path path = Paths.get(filePath);
        return Files.exists(path);
    }

    /**
     * @param fileUrl           file URL
     * @param newFileName       file name; without an extension, the extension comes from fileUrl
     * @param defaultExt        default extension
     * @param contentTypePrefix expected response content-type prefix
     * @param acl               egress policy applied to the fetch
     * @return file path
     */
    public static String saveFromUrl(String fileUrl, String newFileName, String defaultExt,
                                     ContentTypePrefix contentTypePrefix, EgressAcl acl) {
        String filePath;
        if (newFileName.contains(".")) {
            filePath = LocalFileOperator.imagePath + newFileName;
        } else {
            String ext = LocalFileUtil.getFileExtension(fileUrl);
            if (org.apache.commons.lang3.StringUtils.isBlank(ext) && !org.apache.commons.lang3.StringUtils.isNotBlank(defaultExt)) {
                ext = defaultExt;
            }
            filePath = LocalFileOperator.imagePath + newFileName + "." + ext;
        }
        File target = new File(filePath);
        try {
            FileUtils.createParentDirectories(target);
            EgressUrlFetcher.fetchTo(fileUrl, target, contentTypePrefix, acl);
        } catch (IOException e) {
            log.error("saveToLocal", e);
            throw new BaseException(B_SAVE_IMAGE_ERROR);
        }
        return filePath;
    }

    public static MultimediaInfo getAudioFileInfo(String path) {
        try {
            File file = new File(path);
            MultimediaObject multimediaObject = new MultimediaObject(file);
            return multimediaObject.getInfo();
        } catch (Exception e) {
            log.error("Error processing audio file", e);
        }
        return null;
    }
}
